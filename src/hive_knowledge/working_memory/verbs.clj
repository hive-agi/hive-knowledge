;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.working-memory.verbs
  "Boundary of `memory workspace put|get|delta|settle|abandon|activate`.

   Params in, port calls out. Every verb takes a CTX map of ports, so a test
   hands in stubs and nothing is redefined:

     :store              hive-spi IWorkingMemoryStore
     :consolidator       hive-spi IConsolidation, or nil
     :activator          hive-spi IActivation, or nil
     :resolve-workspace  (fn [id]) -> {:kind :card|:plan :title .. :description
                         .. :tags [..]} or nil when the id names nothing
     :caller             {:agent \"<caller id>\" :session \"..\"?}
     :cursor-of          (fn [caller ws]) -> the caller's server-side cursor
     :set-cursor!        (fn [caller ws cursor]) stores it (and subscribes)
     :note-write!        (fn [caller entry]) after every successful write
     :release!           (fn [caller ws]) unsubscribes the caller

   WORKSPACE ID RULE: a workspace is a kanban card id or a plan (epic) memory
   id, `^\\d{14}-[0-9a-f]{8}$`, and it must resolve. Free slugs and per-agent
   workspaces are refused. A refusal is data, {:ok? false :error :wm/..
   :message ..}, never a throw."
  (:require [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [hive-knowledge.working-memory.params :as params]
            [hive-spi.working-memory.ports :as ports]
            [malli.core :as m]))

(def workspace-re
  "What a workspace id must look like: a kanban card id or a plan memory id."
  #"^\d{14}-[0-9a-f]{8}$")

(def default-delta-max-chars "Budget of `delta` when the caller names none." 8000)

(def default-activate-max-chars "Budget of `activate` when the caller names none." 6000)

(def default-get-max-chars "Budget of `get` without a key (the workspace list)." 8000)

(def live-statuses #{:draft :working})

(def sha-max-chars "Longest `sha` a put accepts." 64)

(def branch-max-chars "Longest `branch` a put accepts." 256)

;; =============================================================================
;; Refusals and param coercion (pure)
;; =============================================================================

(defn refusal
  "The data a verb answers when it refuses: {:ok? false :error ERROR :message
   MESSAGE}, with DATA merged in (names keys, never claims)."
  ([error message] (refusal error message nil))
  ([error message data]
   (merge {:ok? false :error error :message message} data)))

(defn- text [s] (when-not (str/blank? (some-> s str)) (str/trim (str s))))

(defn- ->long
  "A non-negative integer from a number or a numeric string; ::bad when the
   value is present and is neither; nil when absent."
  [v]
  (cond
    (nil? v) nil
    (and (integer? v) (not (neg? v))) (long v)
    (and (number? v) (== v (Math/floor (double v))) (not (neg? v))) (long v)
    (string? v) (if-let [s (text v)]
                  (if (re-matches #"\d{1,18}" s) (parse-long s) ::bad)
                  nil)
    :else ::bad))

(defn- ->pos
  "A positive integer budget, DEFAULT when absent, ::bad when malformed or 0."
  [v default]
  (let [n (->long v)]
    (cond (nil? n) default
          (= ::bad n) ::bad
          (pos? n) n
          :else ::bad)))

(defn- ->status [v]
  (some-> (text v) str/lower-case (str/replace #"^:" "") keyword))

(defn parse-cursor
  "A Cursor ({key -> revision}) from a map (string or keyword keys) or its
   JSON/EDN text; nil when absent; ::bad when malformed."
  [v]
  (let [m (cond
            (nil? v) nil
            (map? v) v
            (string? v) (if-let [s (text v)]
                          (let [r (or (try (json/parse-string s) (catch Exception _ nil))
                                      (try (edn/read-string s) (catch Exception _ nil)))]
                            (if (map? r) r ::bad))
                          nil)
            :else ::bad)]
    (if (or (nil? m) (= ::bad m))
      m
      (let [c (into {} (map (fn [[k r]] [(if (keyword? k) (subs (str k) 1) (str k)) (->long r)])) m)]
        (if (every? (fn [[k r]] (and (not (str/blank? k)) (int? r))) c) c ::bad)))))

;; =============================================================================
;; Workspace gate
;; =============================================================================

(defn check-workspace
  "nil when WS is a well-formed id that resolves through CTX, else the
   refusal. A slug, a blank id or an id that names neither a card nor a plan
   is refused."
  [{:keys [resolve-workspace visible?]} ws]
  (let [ws (text ws)]
    (cond
      (nil? ws)
      (refusal :wm/missing-param "workspace is required: a kanban card id or a plan memory id"
               {:param "workspace"})

      (not (re-matches workspace-re ws))
      (refusal :wm/invalid-workspace
               "workspace must be a kanban card id or a plan memory id (yyyyMMddHHmmss-xxxxxxxx); free slugs and per-agent workspaces are refused"
               {:param "workspace"})

      (nil? resolve-workspace)
      (refusal :wm/store-unavailable "no workspace resolver is wired: cannot check the workspace id")

      :else
      (let [info (try (resolve-workspace ws) (catch Exception _ nil))]
        (cond
          (nil? info)
          (refusal :wm/unknown-workspace "the workspace id names neither a kanban card nor a plan memory"
                   {:workspace ws})

          (and visible? (not (try (visible? info) (catch Exception _ false))))
          (refusal :wm/out-of-scope
                   "the workspace's project is not visible from your project (the memory read scope rule)"
                   {:workspace ws}))))))

(defn- missing [param] (refusal :wm/missing-param (str param " is required") {:param param}))

(defn- bad [param why] (refusal :wm/invalid-param (str param " " why) {:param param}))

(defn- unknown-params
  "nil when VERB takes every param of PS, else the refusal naming the others."
  [verb ps]
  (when-let [names (seq (params/unknown verb ps))]
    (refusal :wm/unknown-param (params/unknown-message verb names) {:unknown (vec names)})))

(defn- owner-of [{:keys [caller]}]
  (cond-> {:agent (or (text (:agent caller)) "coordinator")}
    (text (:session caller)) (assoc :session (text (:session caller)))))

(defn- caller-id [ctx] (:agent (owner-of ctx)))

(defn- provenance-of
  "The provenance a write by CTX's caller stores, for an entry owned by OWN
   whose stored provenance is PREV: the ORIGINAL run id is kept (RUN only
   fills one that was never set), and the caller is recorded as :actor
   whenever it is not the owner. nil when there is nothing to record."
  [ctx own prev run]
  (let [run-id (or (text (:run-id prev)) (text run))
        actor  (when (not= (caller-id ctx) (:agent own)) (caller-id ctx))]
    (not-empty (cond-> {}
                 run-id (assoc :run-id run-id)
                 actor  (assoc :actor actor)))))

(defn- put-result
  "The store's answer to a put-cas! of ENTRY, a refusal map when the store
   threw (an entry that does not conform, a store that is down)."
  [{:keys [store] :as ctx} entry expected]
  (try
    ;; The caller's print bindings (an nREPL, a handler binding
    ;; *print-length*) must not reach the store: entry-size and the
    ;; entry budget are measured with pr-str (review 20261206153105-76a33f3e, S6).
    (let [r (binding [*print-length* nil *print-level* nil]
              (ports/put-cas! store entry expected))]
      (when (:ok? r)
        (when-let [f (:note-write! ctx)] (try (f (caller-id ctx) (:entry r)) (catch Exception _ nil))))
      r)
    (catch clojure.lang.ExceptionInfo e
      (refusal (or (:error (ex-data e)) :wm/invalid-entry) (ex-message e)))
    (catch Exception e
      (refusal :wm/store-unavailable (str "the working-memory store failed: " (.getSimpleName (class e)))))))

(defn- store-call
  "(f) under nil print bindings, or a refusal when the store throws."
  [f]
  (try (binding [*print-length* nil *print-level* nil] (f))
       (catch clojure.lang.ExceptionInfo e
         (refusal (or (:error (ex-data e)) :wm/store-unavailable) (ex-message e)))
       (catch Exception e
         (refusal :wm/store-unavailable (str "the working-memory store failed: " (.getSimpleName (class e)))))))

;; =============================================================================
;; put
;; =============================================================================

(defn put
  "File or update one claim. PARAMS: workspace key claim [status draft|working,
   default working] [expected_revision: the revision read; omit to create]
   [sha] [branch] [supersedes: id of a TERMINAL entry] [run].
   Answers the store's PutResult; a conflict carries :current to reconcile."
  [ctx {:keys [workspace key claim status expected_revision sha branch supersedes run owner] :as ps}]
  (let [k   (text key)
        c   (some-> claim str)
        st  (or (->status status) :working)
        exp (->long expected_revision)]
    (or (check-workspace ctx workspace)
        (unknown-params :put ps)
        (cond
          (nil? k) (missing "key")
          (> (count k) 128) (bad "key" "is longer than 128 characters")
          (str/blank? c) (missing "claim")
          (> (count c) ports/claim-max-chars) (bad "claim" (str "is longer than " ports/claim-max-chars " characters"))
          (not (contains? live-statuses st))
          (bad "status" "must be draft or working; a claim becomes settled or abandoned through `workspace settle` / `workspace abandon`")
          (= ::bad exp) (bad "expected_revision" "must be a revision you read (a non-negative integer)")
          (> (count (str (text sha))) sha-max-chars) (bad "sha" (str "is longer than " sha-max-chars " characters"))
          (> (count (str (text branch))) branch-max-chars) (bad "branch" (str "is longer than " branch-max-chars " characters")))
        (let [cur (when (some? exp) (store-call #(ports/get-entry (:store ctx) (text workspace) k)))
              cur (when (and (map? cur) (not (false? (:ok? cur)))) cur)
              own (cond
                    (text owner) {:agent (text owner)}
                    cur (:owner cur)
                    :else (owner-of ctx))]
          (put-result ctx
                      (let [prov (provenance-of ctx own (:provenance cur) run)]
                        (cond-> {:workspace-id (text workspace) :key k :claim c
                                 :owner own :status st}
                          (text sha)        (assoc :sha (text sha))
                          (text branch)     (assoc :branch (text branch))
                          (text supersedes) (assoc :supersedes (text supersedes))
                          prov              (assoc :provenance prov)))
                      exp)))))

;; =============================================================================
;; get / delta
;; =============================================================================

(defn get-entry
  "With key: the entry at it (nil when absent). Without: the workspace as a
   bounded list (max_chars, default 8000), cursor untouched."
  [{:keys [store] :as ctx} {:keys [workspace key max_chars]}]
  (let [ws (text workspace) k (text key) mc (->pos max_chars default-get-max-chars)]
    (or (check-workspace ctx ws)
        (when (= ::bad mc) (bad "max_chars" "must be a positive integer"))
        (if k
          (let [e (store-call #(ports/get-entry store ws k))]
            (if (false? (:ok? e)) e {:ok? true :workspace ws :key k :entry e}))
          (let [d (store-call #(ports/delta-since store ws nil {:max-chars mc}))]
            (if (false? (:ok? d))
              d
              {:ok? true :workspace ws :count (count (:entries d))
               :entries (:entries d) :more? (boolean (:truncated? d))}))))))

(defn delta
  "What the reader has not seen. With `cursor` ({key rev}), reads from it and
   leaves the server cursor alone; without, reads from and ADVANCES the
   caller's server-side cursor (the one the ---WORKSPACE--- block uses).
   Bounded by max_entries and max_chars (default 8000); :more? true means call
   again."
  [{:keys [store] :as ctx} {:keys [workspace cursor max_entries max_chars]}]
  (let [ws  (text workspace)
        cur (parse-cursor cursor)
        me  (->pos max_entries nil)
        mc  (->pos max_chars default-delta-max-chars)]
    (or (check-workspace ctx ws)
        (cond
          (= ::bad cur) (bad "cursor" "must be a JSON object {key: revision}")
          (= ::bad me)  (bad "max_entries" "must be a positive integer")
          (= ::bad mc)  (bad "max_chars" "must be a positive integer"))
        (let [server? (nil? cur)
              from    (if server?
                        (when-let [f (:cursor-of ctx)] (f (caller-id ctx) ws))
                        cur)
              d (store-call #(ports/delta-since store ws from (cond-> {:max-chars mc}
                                                                me (assoc :max-entries me))))]
          (if (false? (:ok? d))
            d
            (do (when (and server? (:set-cursor! ctx))
                  ((:set-cursor! ctx) (caller-id ctx) ws (:cursor d)))
                {:ok? true :workspace ws :count (count (:entries d)) :entries (:entries d)
                 :cursor (:cursor d) :more? (boolean (:truncated? d))
                 :cursor-source (if server? :server :given)}))))))

;; =============================================================================
;; settle / abandon
;; =============================================================================

(def live-key-page-chars "The :max-chars of one page of the live-key check." 16000)

(def live-key-max-pages
  "Pages the live-key check reads at most before it assumes a live key
   remains (the caller then stays subscribed until the block's TTL)."
  8)

(defn- caller-has-live-key?
  "True when the caller still owns a live entry in WS. Reads the workspace in
   bounded pages (`live-key-page-chars`), stops at the first live entry of
   the caller, and answers true (keep the subscription) when
   `live-key-max-pages` pages found none and more remain, or a read failed."
  [{:keys [store] :as ctx} ws]
  (let [mine? #(and (= (caller-id ctx) (get-in % [:owner :agent]))
                    (contains? live-statuses (:status %)))]
    (loop [cursor nil pages 0]
      (let [d (try (ports/delta-since store ws cursor {:max-chars live-key-page-chars})
                   (catch Exception _ ::failed))]
        (cond
          (= ::failed d) true
          (some mine? (:entries d)) true
          (not (:truncated? d)) false
          (>= (inc pages) live-key-max-pages) true
          :else (recur (:cursor d) (inc pages)))))))

(defn- consolidate
  "The consolidation receipt for the terminal ENTRY, or a refusal."
  [{:keys [consolidator]} entry]
  (if (nil? consolidator)
    (refusal :wm/no-consolidator "no consolidator is installed: the entry is terminal in the workspace but not yet in long-term memory")
    (try (ports/consolidate! consolidator entry)
         (catch Exception e
           (refusal :wm/store-unavailable (str "consolidation failed: " (ex-message e)))))))

(defn- submit!
  "Run THUNK through CTX's `:submit!` port, (fn [thunk]); without one, on a
   future. Settle and abandon answer after the put; the consolidation into
   long-term memory (an embed, a store write, edges) runs here, after the
   answer (an earlier bug report: it ran inline, about 60 s a
   settle)."
  [ctx thunk]
  (if-let [f (:submit! ctx)]
    (f thunk)
    (future (thunk)))
  nil)

(defn- consolidate-later
  "Queue the consolidation of the terminal ENTRY and answer its receipt now:
   {:ok? true :status :queued ..}, or the refusal when no consolidator is
   installed (nothing to queue)."
  [{:keys [consolidator] :as ctx} entry]
  (if (nil? consolidator)
    (consolidate ctx entry)
    (do (submit! ctx (fn []
                       (let [r (consolidate ctx entry)]
                         (when (false? (:ok? r))
                           (binding [*out* *err*]
                             (println "working-memory: consolidation failed"
                                      (pr-str (select-keys entry [:workspace-id :key]))
                                      (pr-str (select-keys r [:error :message])))))
                         r)))
        {:ok? true :status :queued
         :workspace-id (:workspace-id entry) :key (:key entry)
         :message "the entry is terminal; its consolidation into the workspace's long-term memory runs after this answer"})))

(defn- terminate
  "Move KEY to TO (:settled | :abandoned) under EXPECTED, answer, and queue
   the consolidation."
  [{:keys [store] :as ctx} ws k exp to claim run]
  (let [cur (store-call #(ports/get-entry store ws k))]
    (cond
      (false? (:ok? cur)) cur
      (nil? cur) (refusal :wm/not-found "no entry at this key" {:key k})
      :else
      (let [prov (provenance-of ctx (:owner cur) (:provenance cur) run)
            r (put-result ctx
                          (cond-> (-> cur
                                      (dissoc :revision :updated :provenance)
                                      (assoc :status to :claim (or claim (:claim cur))))
                            prov (assoc :provenance prov))
                          exp)]
        (if-not (:ok? r)
          r
          (let [receipt (consolidate-later ctx (:entry r))]
            (when (and (:release! ctx) (not (caller-has-live-key? ctx ws)))
              ((:release! ctx) (caller-id ctx) ws))
            {:ok? true :entry (:entry r) :consolidation receipt}))))))

(defn settle
  "Settle KEY: put it to :settled under expected_revision (required), with an
   optional final `claim`, then fold it into the workspace's ONE long-term
   memory. Answers {:ok? true :entry .. :consolidation <receipt>}."
  [ctx {:keys [workspace key expected_revision claim run] :as ps}]
  (let [ws (text workspace) k (text key) exp (->long expected_revision)
        c (some-> claim str)]
    (or (check-workspace ctx ws)
        (unknown-params :settle ps)
        (cond
          (nil? k) (missing "key")
          (nil? exp) (missing "expected_revision")
          (= ::bad exp) (bad "expected_revision" "must be a revision you read (a non-negative integer)")
          (and (some? c) (str/blank? c)) (bad "claim" "must not be blank")
          (and c (> (count c) ports/claim-max-chars)) (bad "claim" (str "is longer than " ports/claim-max-chars " characters")))
        (terminate ctx ws k exp :settled (when-not (str/blank? c) c) run))))

(defn abandon
  "Abandon KEY: put it to :abandoned under expected_revision (required); the
   `reason` (required) becomes its claim and one line in the workspace
   memory's Abandoned section. Mints no new memory."
  [ctx {:keys [workspace key expected_revision reason run] :as ps}]
  (let [ws (text workspace) k (text key) exp (->long expected_revision)
        why (text reason)]
    (or (check-workspace ctx ws)
        (unknown-params :abandon ps)
        (cond
          (nil? k) (missing "key")
          (nil? exp) (missing "expected_revision")
          (= ::bad exp) (bad "expected_revision" "must be a revision you read (a non-negative integer)")
          (nil? why) (missing "reason")
          (> (count why) ports/claim-max-chars) (bad "reason" (str "is longer than " ports/claim-max-chars " characters")))
        (terminate ctx ws k exp :abandoned why run))))

;; =============================================================================
;; activate
;; =============================================================================

(defn activate
  "The bundle to start work on WORKSPACE from: card title and description,
   settled entries, live entries, KG neighbours 1-2 hops out, and a cursor
   past every entry returned. Subscribes the caller to the ---WORKSPACE---
   block from that cursor. max_chars (default 6000), hops 1|2 (default 1)."
  [{:keys [activator] :as ctx} {:keys [workspace max_chars hops]}]
  (let [ws (text workspace)
        mc (->pos max_chars default-activate-max-chars)
        h  (->pos hops 1)]
    (or (check-workspace ctx ws)
        (cond
          (= ::bad mc) (bad "max_chars" "must be a positive integer")
          (or (= ::bad h) (> h 2)) (bad "hops" "must be 1 or 2")
          (nil? activator) (refusal :wm/no-activator "no activator is installed"))
        (try
          (assoc (ports/activate activator ws {:max-chars mc :hops h :caller (caller-id ctx)})
                 :ok? true)
          (catch Exception e
            (refusal :wm/store-unavailable (str "activation failed: " (ex-message e))))))))

;; =============================================================================
;; help
;; =============================================================================

(def help-text
  "The `memory command=\"workspace help\"` answer, as shipped."
  (str/join
   "\n"
   ["memory workspace: the short-term memory of ONE kanban card or plan (epic). Claims with a status, a bounded delta, and settle-time consolidation into ONE long-term memory linked to the card."
    "workspace (every verb, REQUIRED): a kanban card id or a plan memory id, yyyyMMddHHmmss-xxxxxxxx. Never per agent; free slugs are refused."
    "  put      key claim [status draft|working, default working] [expected_revision: the revision you read; omit to create] [sha] [branch] [supersedes: id of a settled/abandoned entry] [run] [owner: reassign; an update otherwise keeps the stored owner and records you as actor]"
    "           -> {:ok? true :entry ..}; a conflict answers {:ok? false :error :wm/revision-conflict :current ..}: reconcile against :current and put again with its :revision."
    "  get      [key] [max_chars]  -> one entry, or the workspace as a bounded list (cursor untouched)."
    "  delta    [cursor {key: rev}] [max_entries] [max_chars, default 8000]  -> what you have not seen; without cursor it reads and advances YOUR server cursor (the one ---WORKSPACE--- uses). :more? true means call again."
    "  settle   key expected_revision [claim: final text] [run]  -> terminal :settled at once; folded into the workspace's long-term memory (type knowledge, tag wm-workspace:<id>, derived-from edge to the card) after the answer (:consolidation :status :queued)."
    "  abandon  key expected_revision reason [run]  -> terminal :abandoned; one line in that memory's Abandoned section, no new memory."
    "  activate [max_chars, default 6000] [hops 1|2, default 1]  -> card title and description, settled, live, KG neighbours, cursor; subscribes you to the ---WORKSPACE--- block."
    "A settled or abandoned entry is immutable: replace it with a put at a NEW key naming it in supersedes."
    "Refusals are data: {:ok? false :error :wm/<reason> :message ..}. Example: memory command=\"workspace put\" workspace=20261206145338-62fa303d key=plan claim=\"step 2 green\""]))

(defn help
  "The help answer."
  [_ctx _params]
  {:ok? true :help help-text})

;; =============================================================================
;; Contracts
;; =============================================================================

(def Ctx
  [:map
   [:store {:optional true} :any]
   [:consolidator {:optional true} :any]
   [:activator {:optional true} :any]
   [:resolve-workspace {:optional true} [:maybe ifn?]]
   [:caller {:optional true} [:maybe :map]]])

(def Reply [:map [:ok? :boolean]])

(m/=> refusal [:function
               [:=> [:cat :keyword :string] Reply]
               [:=> [:cat :keyword :string [:maybe :map]] Reply]])
(m/=> parse-cursor [:=> [:cat :any] :any])
(m/=> check-workspace [:=> [:cat Ctx :any] [:maybe Reply]])
(m/=> put [:=> [:cat Ctx :map] Reply])
(m/=> get-entry [:=> [:cat Ctx :map] Reply])
(m/=> delta [:=> [:cat Ctx :map] Reply])
(m/=> settle [:=> [:cat Ctx :map] Reply])
(m/=> abandon [:=> [:cat Ctx :map] Reply])
(m/=> activate [:=> [:cat Ctx :map] Reply])
(m/=> help [:=> [:cat :any :any] Reply])
