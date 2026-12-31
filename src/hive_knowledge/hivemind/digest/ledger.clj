(ns hive-knowledge.hivemind.digest.ledger
  "Domain layer: the pending-digest ledger. Pure.

   A ledger records which digest keys are in flight (and who waits on each)
   and which finished digests are parked for which caller. Every operation is
   a transition: it takes a ledger (and the current time where expiry
   matters) and answers the next ledger, plus an outcome where the caller
   needs one. No atom, clock or thread lives here; the application layer owns
   the atom and the adapters own time and threads.

   Bounds, all enforced by these transitions:
     pending    in-flight keys plus parked digests stay within :max-pending.
                Admitting a new key evicts the oldest parked digests to make
                room; a cap filled by in-flight keys alone refuses (:full)
                WITHOUT evicting anything.
     per caller at most :max-per-caller parked digests (oldest dropped).
     lifetime   a parked digest expires after :ready-ttl-ms, because some host
                read paths run the row transform but never render blocks, so
                nobody may ever take it."
  (:require [clojure.string :as str]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defrecord Limits [max-pending max-per-caller ready-ttl-ms])

(def default-limits
  (map->Limits {:max-pending 64 :max-per-caller 8 :ready-ttl-ms 300000}))

(defrecord Waiter [caller project since])

(defrecord Parked [a m since project at])

(defn parked->entry
  "The wire shape of a parked digest: a plain map without the parking time
   or nil fields."
  [^Parked p]
  (into {} (remove (comp nil? val)) (select-keys p [:a :m :since :project])))

(defprotocol ILedger
  (admit [ledger key waiter now]
    "Ask for a digest of `key` on behalf of `waiter`. Answers
     [ledger' outcome], outcome one of :inflight (already running; `waiter`
     now waits on it too), :full (in-flight keys alone fill the cap; nothing
     changed but expiry), :new (the caller must schedule the job).")
  (settle [ledger key agent-id text now]
    "The digest of in-flight `key` finished as `text`: park it once for every
     distinct caller waiting on it and drop the key. Answers ledger'.")
  (abandon [ledger key]
    "Drop in-flight `key` without parking anything (the job failed or was
     refused). Answers ledger'.")
  (take-for [ledger caller n max-chars now]
    "Take up to `n` parked digests for `caller`, oldest first, whose printed
     vector fits `max-chars` (the first is always taken so an oversized one
     cannot wedge the queue). Answers [ledger' entries], entries as wire maps.")
  (pending-count [ledger]
    "In-flight keys plus parked digests."))

;; ---------------------------------------------------------------------------
;; Pure helpers over the two maps

(defn- ready-count [ready]
  (reduce + 0 (map count (vals ready))))

(defn- prune [ready]
  (into {} (filter (comp seq val)) ready))

(defn- expire [ready ttl now]
  (prune (update-vals ready (fn [q] (filterv #(> (+ (:at %) ttl) now) q)))))

(defn- evict-oldest [ready]
  (if-let [caller (some->> (seq ready)
                           (apply min-key #(:at (first (val %))))
                           key)]
    (prune (update ready caller #(vec (rest %))))
    ready))

(defn- make-room
  "Evict parked digests, oldest first, until in-flight plus parked is under
   `cap` or nothing parked is left."
  [inflight ready cap]
  (loop [ready ready]
    (if (and (>= (+ (count inflight) (ready-count ready)) cap)
             (pos? (ready-count ready)))
      (recur (evict-oldest ready))
      ready)))

(defn- first-waiter-per-caller
  "One waiter per distinct caller, the first to ask deciding :project and :since."
  [waiters]
  (vals (reduce (fn [m w] (if (contains? m (:caller w)) m (assoc m (:caller w) w)))
                (array-map)
                waiters)))

(defn- take-within [q n max-chars]
  (loop [taken [] size 2 [e & more :as q] (seq q)]
    (if (or (empty? q) (>= (count taken) n))
      taken
      (let [size' (+ size (count (pr-str (parked->entry e))) (if (seq taken) 1 0))]
        (if (and (seq taken) (> size' max-chars))
          taken
          (recur (conj taken e) size' more))))))

(defrecord Ledger [inflight ready ^Limits limits]
  ILedger
  (admit [this key waiter now]
    (let [ready (expire ready (:ready-ttl-ms limits) now)
          this (assoc this :ready ready)]
      (cond
        (contains? inflight key)
        [(update-in this [:inflight key] #(if (some #{waiter} %) % (conj % waiter)))
         :inflight]

        (>= (count inflight) (:max-pending limits))
        [this :full]

        :else
        [(assoc this
                :ready (make-room inflight ready (:max-pending limits))
                :inflight (assoc inflight key [waiter]))
         :new])))

  (settle [this key agent-id text now]
    (let [waiters (get inflight key)
          inflight (dissoc inflight key)
          ready (reduce (fn [ready {:keys [caller project since]}]
                          (update ready caller
                                  (fn [q]
                                    (->> (->Parked agent-id text since project now)
                                         (conj (or q []))
                                         (take-last (:max-per-caller limits))
                                         vec))))
                        ready
                        (first-waiter-per-caller waiters))]
      (assoc this
             :inflight inflight
             :ready (make-room inflight ready (inc (:max-pending limits))))))

  (abandon [this key]
    (update this :inflight dissoc key))

  (take-for [this caller n max-chars now]
    (if (str/blank? (str caller))
      [this nil]
      (let [ready (expire ready (:ready-ttl-ms limits) now)
            taken (take-within (get ready caller) n max-chars)
            ready (prune (update ready caller #(vec (drop (count taken) %))))]
        [(assoc this :ready ready) (not-empty (mapv parked->entry taken))])))

  (pending-count [_]
    (+ (count inflight) (ready-count ready))))

(defn empty-ledger
  ([] (empty-ledger default-limits))
  ([limits] (->Ledger {} {} (map->Limits (merge default-limits limits)))))

;; ---------------------------------------------------------------------------
;; Contracts

(def ParkedMap
  "A Parked record (or map of the same keys): agent, digest text, the :since
   the waiter asked from, its project, and the parking time."
  [:map [:a :any] [:m :any] [:since :any] [:project :any] [:at :any]])

(def WireEntry
  "A parked digest on the wire: a plain map, nil fields dropped."
  [:map [:a :any] [:m :any]
   [:since {:optional true} :any] [:project {:optional true} :any]])

(def Waiter?
  "A Waiter record (the gen builds one concrete waiter)."
  [:fn {:gen/schema :nil :gen/fmap (fn [_] (->Waiter "caller" "project" 0))}
   #(instance? hive_knowledge.hivemind.digest.ledger.Waiter %)])

(def Ledger?
  "A value implementing the ILedger port (the gen builds an empty ledger)."
  [:fn {:gen/schema :nil :gen/fmap (fn [_] (empty-ledger))}
   #(satisfies? ILedger %)])

(m/=> parked->entry [:=> [:cat ParkedMap] WireEntry])
(m/=> admit [:=> [:cat Ledger? :any Waiter? number?]
             [:tuple Ledger? [:enum :inflight :full :new]]])
(m/=> settle [:=> [:cat Ledger? :any :any :any number?] Ledger?])
(m/=> abandon [:=> [:cat Ledger? :any] Ledger?])
(m/=> take-for [:=> [:cat Ledger? :any int? int? number?]
                [:tuple Ledger? [:maybe [:sequential WireEntry]]]])
(m/=> pending-count [:=> [:cat Ledger?] nat-int?])
(m/=> empty-ledger [:function [:=> [:cat] Ledger?] [:=> [:cat [:maybe :map]] Ledger?]])
