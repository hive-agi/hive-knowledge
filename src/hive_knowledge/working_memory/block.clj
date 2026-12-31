;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.working-memory.block
  "The ---WORKSPACE--- block: a bounded delta of the caller's workspace that
   arrives by itself on the caller's next tool call.

   Registered as `:block/workspace` through hive-knowledge.host.ext/register!
   (the pattern of activation/block.clj); the host renders it as
   ---WORKSPACE---.

   STATE, all bounded:
     subscriptions  caller -> {:order [ws ..] most recently written first
                               :subs  {ws {:cursor {key rev} :seen n}}}
                    200 callers, 2 h TTL renewed by every write to the entry,
                    LRU. `activate` subscribes; settle/abandon of the caller's
                    last live key unsubscribes.
     writes         ws -> n, bumped on every successful write through the
                    verbs. A subscriber whose :seen equals its workspace's
                    counter has nothing new: the emitter answers nil after a
                    map lookup and never queries the store.

   BODY: `{:ws :n :more? :entries [{:key :rev :status :owner :claim :sha?
   :supersedes?}] :read \"memory command=...\"}`, claims clipped to 400
   chars, the delta read with :max-chars 3400, and the printed body held
   under `max-body-chars` (3800) by dropping trailing entries, so the host's
   4000-char per-block cut never truncates a body whose cursor already moved.
   The cursor advances ONLY over the entries the body carries. The caller's
   own writes are not echoed back to it: they advance its cursor (the writer
   has seen them) but take no room in the body."
  (:refer-clojure :exclude [reset!])
  (:require [hive-dsl.bounded-atom :refer [bounded-atom bput! bget bclear!
                                           register-sweepable!]]
            [hive-spi.working-memory.ports :as ports]
            [hive-spi.working-memory.registry :as wm-registry]
            [malli.core :as m]
            [taoensso.timbre :as log]))

(def extension-key
  "Block key this addon registers under; renders as ---WORKSPACE---."
  :block/workspace)

(def delta-max-chars "The :max-chars of the emitter's delta read." 3400)

(def claim-clip "Characters of a claim the block carries." 400)

(def max-body-chars
  "The printed body never exceeds this; below the host's 4000 cut."
  3800)

(defonce ^{:doc "Caller -> {:order [ws ..] :subs {ws {:cursor :seen}}}."}
  subscriptions
  (bounded-atom {:max-entries 200 :ttl-ms 7200000 :eviction-policy :lru}))
(register-sweepable! subscriptions :working-memory-subscriptions)

(defonce ^{:doc "Workspace id -> write count since this JVM started."}
  writes
  (bounded-atom {:max-entries 5000 :eviction-policy :lru}))
(register-sweepable! writes :working-memory-writes)

(defn reset!
  "Forget every subscription and write counter. For testing."
  []
  (bclear! subscriptions)
  (bclear! writes))

;; =============================================================================
;; Subscription state
;; =============================================================================

(defn write-count
  "Writes seen to WS through the verbs."
  [ws]
  (long (or (bget writes ws) 0)))

(defn subscription
  "The caller's subscription to WS, or nil."
  [caller ws]
  (get-in (bget subscriptions caller) [:subs ws]))

(defn subscribed?
  "True when CALLER is subscribed to WS."
  [caller ws]
  (some? (subscription caller ws)))

(defn cursor-of
  "The caller's server-side cursor for WS, or nil."
  [caller ws]
  (:cursor (subscription caller ws)))

(defn- put-sub! [caller ws f]
  (when caller
    (let [cur (or (bget subscriptions caller) {:order [] :subs {}})
          sub (f (get-in cur [:subs ws]))]
      (bput! subscriptions caller
             (if sub
               (-> cur
                   (assoc-in [:subs ws] sub)
                   (update :order #(vec (distinct (cons ws (remove #{ws} %))))))
               (-> cur
                   (update :subs dissoc ws)
                   (update :order #(vec (remove #{ws} %))))))))
  nil)

(defn subscribe!
  "Subscribe CALLER to WS from CURSOR. The subscriber is treated as current
   with every write so far ONLY when CURSOR covers them, which the caller
   asserts by passing SEEN (the write count it read before its read); without
   SEEN the next emitter call reads the delta once."
  ([caller ws cursor] (subscribe! caller ws cursor nil))
  ([caller ws cursor seen]
   (put-sub! caller ws (fn [_] {:cursor (or cursor {}) :seen (if seen (long seen) -1)}))))

(defn set-cursor!
  "Store the caller's server-side CURSOR for WS (the `delta` verb), keeping or
   creating the subscription. :seen is left alone, so the block still checks
   whether writes arrived after the read. An unshown key (see `reader-cursor`)
   the new cursor now covers is no longer unshown."
  [caller ws cursor]
  (put-sub! caller ws (fn [sub]
                        (let [cursor (or cursor {})
                              sub    (assoc (or sub {:seen -1}) :cursor cursor)
                              left   (into {} (remove (fn [[k _]] (contains? cursor k)))
                                           (:unshown sub))]
                          (if (seq left)
                            (assoc sub :unshown left)
                            (dissoc sub :unshown))))))

(defn reader-cursor
  "The cursor the `delta` verb reads from for CALLER in WS: the server cursor
   WITHOUT the keys the block advanced it over but never showed (the
   caller's own writes, by caller id). So `delta` returns every entry the
   server cursor passed without the caller seeing it: two sessions that both
   resolve to one caller id (\"coordinator\") no longer lose each other's
   keys. nil when not subscribed."
  [caller ws]
  (when-let [{:keys [cursor unshown]} (subscription caller ws)]
    (apply dissoc (or cursor {}) (keys unshown))))

(defn unsubscribe!
  "Drop CALLER's subscription to WS."
  [caller ws]
  (put-sub! caller ws (constantly nil)))

(defn note-write!
  "Count a successful write of ENTRY by CALLER: bump the workspace counter
   and, when CALLER is subscribed to it, move it first in CALLER's order."
  [caller e]
  (when-let [ws (:workspace-id e)]
    (bput! writes ws (inc (write-count ws)))
    (when (subscribed? caller ws)
      (put-sub! caller ws identity)))
  nil)

;; =============================================================================
;; Body (pure)
;; =============================================================================

(defn- clip [s n]
  (let [s (str s)]
    (if (> (count s) n) (str (subs s 0 n) "...") s)))

(def field-clip
  "Characters the block carries of each string field besides the claim."
  {:key 128 :owner 128 :sha 64 :branch 256 :supersedes 64})

(defn wire-entry
  "ENTRY as the block carries it: EVERY string field clipped (claim to
   `claim-clip`, the rest to `field-clip`), so no one field can make an entry
   larger than a body."
  [{:keys [key revision status owner claim sha branch supersedes]}]
  (cond-> {:key (clip key (:key field-clip)) :rev revision :status status
           :owner (clip (:agent owner) (:owner field-clip))
           :claim (clip claim claim-clip)}
    sha (assoc :sha (clip sha (:sha field-clip)))
    branch (assoc :branch (clip branch (:branch field-clip)))
    supersedes (assoc :supersedes (clip supersedes (:supersedes field-clip)))))

(defn read-hint
  "How to read the rest of WS."
  [ws]
  (str "memory command=\"workspace delta\" workspace=" ws))

(defn body-of
  "The block body for WS over the wire ENTRIES and MORE?: trailing entries
   are dropped until it prints within `max-body-chars`, but a non-empty WIRE
   always keeps its first entry (its claim cut further when even that one
   would not fit), so one oversized entry can never stall the cursor.
   Answers [body kept]: KEPT is how many entries the body carries."
  [ws wire more?]
  (let [wire (vec wire)
        body (fn [es] {:ws ws :n (count es) :more? (boolean (or more? (< (count es) (count wire))))
                       :entries es :read (read-hint ws)})
        fits? (fn [b] (<= (count (pr-str b)) max-body-chars))]
    (loop [n (count wire)]
      (let [b (body (subvec wire 0 n))]
        (cond
          (fits? b) [b n]
          (> n 1) (recur (dec n))
          :else
          (let [e (first wire)
                room (max 0 (- max-body-chars (count (pr-str (body [(assoc e :claim "")]))) 8))]
            [(body [(update e :claim clip room)]) 1]))))))

;; =============================================================================
;; Emitter
;; =============================================================================

(defn- pending-ws
  "The first workspace of CALLER's order with writes it has not seen."
  [caller]
  (let [{:keys [order subs]} (bget subscriptions caller)]
    (some (fn [ws] (when (not= (:seen (get subs ws)) (write-count ws)) ws)) order)))

(defn emit
  "The body for CALLER through STORE, or nil. Pure of the host: STORE is any
   IWorkingMemoryStore. Advances the cursor over the entries it returns, and
   over the caller's own entries, never over the rest."
  [store caller]
  (when-let [ws (and caller (pending-ws caller))]
    (let [seen-now (write-count ws)
          {:keys [cursor]} (subscription caller ws)
          d (ports/delta-since store ws cursor {:max-chars delta-max-chars})
          entries (:entries d)
          own? #(= caller (get-in % [:owner :agent]))
          others (vec (remove own? entries))
          [b kept] (body-of ws (mapv wire-entry others) (:truncated? d))
          emitted (set (map :key (subvec others 0 kept)))
          advanced (reduce (fn [c e]
                             (if (or (own? e) (contains? emitted (:key e)))
                               (assoc c (:key e) (:revision e))
                               c))
                           (or cursor {})
                           entries)
          ;; own entries the cursor passes without showing them: `delta`
          ;; still returns them (see `reader-cursor`)
          unshown (into {} (comp (filter own?) (map (juxt :key :revision))) entries)
          done? (and (not (:truncated? d)) (= kept (count others)))]
      (put-sub! caller ws (fn [sub] (when sub
                                      (cond-> (assoc sub :cursor advanced
                                                     :seen (if done? seen-now (:seen sub)))
                                        (seq unshown) (update :unshown merge unshown)))))
      (when (pos? kept) b))))

(defonce ^{:doc "The scope gate: (fn [ws]) -> true when the caller of the request in
                 flight may see WS (the addon installs the memory read scope
                 rule), or nil for no gate."}
  visible-fn
  (atom nil))

(defn set-visible!
  "Install F, (fn [ws]) -> boolean, as the block's scope gate; nil removes it."
  [f]
  (clojure.core/reset! visible-fn f)
  nil)

(defn- drop-invisible!
  "Unsubscribe CALLER from every pending workspace the gate refuses, so no
   body of it is ever read or emitted. Bounded by the caller's subscriptions."
  [caller]
  (when-let [f @visible-fn]
    (loop [n (count (:order (bget subscriptions caller)))]
      (when-let [ws (and (pos? n) (pending-ws caller))]
        (when-not (try (f ws) (catch Throwable _ false))
          (unsubscribe! caller ws)
          (recur (dec n)))))))

(defn emitter
  "Registered `:block/workspace` emitter: request ctx -> body, or nil. An
   idle or unsubscribed caller costs a map lookup and no store query. A
   workspace the scope gate refuses is unsubscribed before any read."
  [{:keys [caller-id]}]
  (try
    (when (and caller-id (pending-ws caller-id) (wm-registry/store-set?)
               (do (drop-invisible! caller-id) (pending-ws caller-id)))
      ;; sizes are measured with pr-str: never under the caller's print bindings
      (binding [*print-length* nil *print-level* nil]
        (emit (wm-registry/get-store) caller-id)))
    (catch Throwable t
      (log/debug t "working-memory/block: emitter failed; no workspace block this call")
      nil)))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Body
  [:map {:closed true}
   [:ws :string] [:n nat-int?] [:more? :boolean]
   [:entries [:vector :map]] [:read :string]])

(m/=> reset! [:=> [:cat] :nil])
(m/=> write-count [:=> [:cat :any] :int])
(m/=> subscription [:=> [:cat :any :any] [:maybe :map]])
(m/=> subscribed? [:=> [:cat :any :any] :boolean])
(m/=> cursor-of [:=> [:cat :any :any] [:maybe ports/Cursor]])
(m/=> subscribe! [:function
                  [:=> [:cat :any :string [:maybe ports/Cursor]] :nil]
                  [:=> [:cat :any :string [:maybe ports/Cursor] [:maybe :int]] :nil]])
(m/=> set-cursor! [:=> [:cat :any :string [:maybe ports/Cursor]] :nil])
(m/=> reader-cursor [:=> [:cat :any :any] [:maybe ports/Cursor]])
(m/=> unsubscribe! [:=> [:cat :any :string] :nil])
(m/=> note-write! [:=> [:cat :any [:maybe :map]] :nil])
(m/=> wire-entry [:=> [:cat :map] :map])
(m/=> read-hint [:=> [:cat :string] :string])
(m/=> body-of [:=> [:cat :string [:sequential :map] :any] [:tuple Body nat-int?]])
(m/=> emit [:=> [:cat :any :any] [:maybe Body]])
(m/=> emitter [:=> [:cat [:maybe :map]] [:maybe Body]])
