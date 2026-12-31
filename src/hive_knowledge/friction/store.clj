;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.friction.store
  "Boundary: tool-friction reports in and out of the memory store.

   Every function takes the store as its first argument: a hive-spi
   IMemoryStore, so a test hands in a stub record and the live addon hands in
   the active store. The decisions (identity, tags, merge) are all made by
   hive-knowledge.friction.core; this namespace only reads and writes.

   Facade fns at the bottom resolve the active store for callers that hold
   none (the MCP command handlers and the catchup block)."
  (:require [hive-knowledge.friction.core :as fc]
            [hive-spi.memory.ports :as ports]
            [hive-spi.memory.registry :as registry]
            [hive-knowledge.friction.hypothesis :as hyp]
            [hive-knowledge.friction.hypothesizer :as hz]
            [hive-knowledge.friction.schema :as s]
            [malli.core :as m]
            [hive-spi.memory.contract :as contract]
            [taoensso.timbre :as log]))

;; =============================================================================
;; Collect
;; =============================================================================

(defn read-failure
  "The store failure a read answered, or nil when R is a real answer (an
   entry, a sequence of entries, or nil for absence). A store whose backend
   is down answers a map such as {:success? false :error :circuit-open}: a
   failed read, never an absent entry, and never judged as one. Answers
   {:error <the store's error> :result <the answer, printed>}."
  [r]
  (when (and (map? r)
             (or (contract/failure? r)
                 (and (contains? r :error) (not (string? (:id r))))))
    {:error  (let [e (:error r)] (if (keyword? e) e (pr-str e)))
     :result (pr-str r)}))

(defn- unavailable
  "The {:status :store-unavailable} answer for the READ that failed with
   FAILURE: names the store failure and says nothing was judged."
  [read failure]
  (merge {:status  :store-unavailable
          :read    read
          :message (str "the memory store failed the " (name read) " read ("
                        (pr-str (:error failure))
                        "); the entry was not judged, retry when the store answers")}
         failure))

(defn- lookup-fingerprint
  "{:entry e-or-nil} from a complete read for fingerprint FP, or
   {:failure ..} when the read failed: absence and a down store differ."
  [store fp]
  (let [r (ports/query-entries store {:type fc/entry-type
                                      :tags [(str "friction-fp:" fp)]
                                      :limit 1})]
    (cond
      (read-failure r)  {:failure (read-failure r)}
      (sequential? r)   {:entry (first r)}
      (nil? r)          {:entry nil}
      :else             {:failure {:error :unexpected-read :result (pr-str r)}})))

(defn- written?
  "True when update-entry! answered RES as landed or queued: neither nil
   (unknown id) nor a failure map (a refused write is not a write)."
  [res]
  (and (some? res) (not (contract/failure? res))))

(defn find-by-fingerprint
  "The stored friction whose fingerprint is FP, or nil (absent, or the read
   failed: `record!` tells those apart through lookup-fingerprint)."
  [store fp]
  (:entry (lookup-fingerprint store fp)))

(defn open-entries
  "Stored frictions with status :open, at most LIMIT."
  [store limit]
  (ports/query-entries store {:type fc/entry-type
                              :tags ["friction-status:open"]
                              :limit limit}))

;; =============================================================================
;; Boundary
;; =============================================================================

(defn record!
  "Record REPORT. A new friction is written as a fresh entry; a friction
   already stored under the same fingerprint gains a sighting instead, so
   distinct agents accumulate on one entry rather than as duplicates.

   Returns {:status :recorded|:sighted :id .. :fingerprint .. :count ..}, or
   {:status :invalid :errors ..} when REPORT is not a FrictionReport, or
   {:status :not-written :result ..} when the store refused the write, or
   {:status :store-unavailable ..} when the fingerprint read failed: a failed
   read is not 'no such friction yet', so nothing is written (a fresh entry
   would duplicate the one the store could not show)."
  [store report]
  (if-let [errors (fc/report-errors report)]
    {:status :invalid :errors errors}
    (let [fp (fc/fingerprint report)
          {:keys [entry failure]} (lookup-fingerprint store fp)]
      (cond
        failure
        (assoc (unavailable :fingerprint failure) :fingerprint fp)

        entry
        (let [tags (fc/merge-sighting (mapv str (:tags entry)) report)
              res  (ports/update-entry! store (:id entry) {:tags tags})]
          (if (written? res)
            {:status :sighted :id (:id entry) :fingerprint fp
             :count (fc/sighting-count tags)}
            {:status :not-written :result res}))

        :else
        (let [res (ports/add-entry! store (fc/report->entry report))]
          (if (string? res)
            {:status :recorded :id res :fingerprint fp :count 1}
            {:status :not-written :result res}))))))

(defn resolve!
  "Resolve a tool-friction by ID through the store port. Only its tags change:
   the entry identity, content and any KG edges attached to the ID survive.
   Missing or non-friction IDs are invalid, and a refused update is reported.
   A failed read (circuit open, timeout, backend error) answers
   {:status :store-unavailable}: the entry was not judged, so neither
   validation message applies. A fixed resolution answers where the fix
   lives (:ref, :branch)."
  [store id resolution]
  (let [entry (ports/get-entry store id)]
    (if-let [failure (read-failure entry)]
      (assoc (unavailable :entry failure) :id id)
      (if entry
        (if (= fc/entry-type (some-> (:type entry) name))
          (let [transition (fc/resolve-tags (mapv str (:tags entry)) resolution)]
            (if (= :invalid (:status transition))
              transition
              (let [written (ports/update-entry! store id {:tags (:tags transition)})]
                (if (written? written)
                  (cond-> {:status :resolved :id id :resolution (:resolution resolution)}
                    (:ref resolution)    (assoc :ref (:ref resolution))
                    (:branch resolution) (assoc :branch (:branch resolution)))
                  {:status :not-written :id id :result written}))))
          {:status :invalid :errors {:id ["must identify a tool-friction entry"]}})
        {:status :invalid :errors {:id ["tool-friction entry not found"]}}))))

;; =============================================================================
;; Facade
;; =============================================================================

(defn active-store
  "The active memory store, or nil when none is configured."
  []
  (when (registry/store-set?) (registry/get-store)))

(defn list-open
  "Up to N open frictions, worst first: {:status :ok :rows [Summary ..]}, or
   {:status :store-unavailable ..} when the read failed. A failed read is
   never reported as zero open frictions. {:status :no-store} without a store."
  [store n]
  (if-not store
    {:status :no-store}
    (let [r (open-entries store 200)]
      (if-let [failure (or (read-failure r)
                           (when-not (and (sequential? r) (every? map? r))
                             {:error :unexpected-read :result (pr-str r)}))]
        (unavailable :open-frictions failure)
        {:status :ok
         :rows   (->> r (map fc/entry->summary) fc/rank-summaries (take n) vec)}))))

(defn top-open
  "Up to N open frictions, worst first, as Summaries. [] without a store or
   when the read failed (the catchup block shows nothing rather than error
   rows; `list-open` is the answer that tells the two apart)."
  ([n] (top-open (active-store) n))
  ([store n]
   (let [r (list-open store n)]
     (if (= :ok (:status r)) (:rows r) []))))

(defn pending-hypotheses
  "Hypotheses awaiting review, at most LIMIT. [] without a store."
  ([limit] (pending-hypotheses (active-store) limit))
  ([store limit]
   (if-not store
     []
     (vec (ports/query-entries store {:type hyp/candidate-type
                                      :tags [hyp/queue-tag]
                                      :limit limit})))))

(def pending-count-read-limit
  "Rows read to count the review queue on a store that cannot count. A
   count that reaches it is reported as a floor (:at-least? true)."
  1000)

(defn- store-counter
  "hive-spi's count-entries when STORE implements IMemoryStoreCount, else
   nil. Resolved at run time: the port exists from hive-spi 1.4.12 on."
  [store]
  (when-let [proto (try (some-> (requiring-resolve 'hive-spi.memory.ports/IMemoryStoreCount) deref)
                        (catch Exception _ nil))]
    (when (satisfies? proto store)
      (try (requiring-resolve 'hive-spi.memory.ports/count-entries)
           (catch Exception _ nil)))))

(defn pending-count
  "How many hypotheses await review: {:count n :at-least? bool}. The store's
   own count when it can count (exact); otherwise a read bounded by
   `pending-count-read-limit`, whose count is a floor when it fills. Never
   the length of a display page. {:count 0 :at-least? false} without a
   store."
  ([] (pending-count (active-store)))
  ([store]
   (let [opts {:type hyp/candidate-type :tags [hyp/queue-tag]}]
     (cond
       (not store) {:count 0 :at-least? false}

       :else
       (if-let [count! (store-counter store)]
         {:count (long (count! store opts)) :at-least? false}
         (let [rows (ports/query-entries store (assoc opts :limit pending-count-read-limit))
               n    (if (sequential? rows) (count rows) 0)]
           {:count n :at-least? (>= n pending-count-read-limit)}))))))

(defn entries?
  "True when a query-entries answer is a sequence of entries. A store whose
   backend failed answers a map (e.g. {:error :milvus/read-incomplete
   :partial []}), which seqs as key/value pairs, never as entries."
  [result]
  (and (sequential? result) (every? map? result)))

(m/=> entries? [:=> [:cat :any] :boolean])

(defn- ask-group
  "{:written [..]} for GROUP, or {:error {:key :tool :model :provider
   :message}} when the model call throws."
  [store hypothesizer g]
  (try
    {:written (vec (for [h (hz/hypothesize hypothesizer g)
                         :let [res (ports/add-entry! store (hyp/hypothesis->entry h g))]
                         :when (string? res)]
                     {:id res :tool (:tool-cmd g) :title (:title h)
                      :lab-ready (hyp/lab-ready? h)}))}
    (catch Throwable t
      (log/warn "friction hypothesizer: model call failed for" (:tool-cmd g) ":" (ex-message t))
      {:error (merge {:key (:key g) :tool (:tool-cmd g)}
                     (hz/identity-of hypothesizer)
                     {:reason  (or (:reason (ex-data t)) :call-failed)
                      :message (or (ex-message t) (.getName (class t)))})})))

(defn hypothesize!
  "Ask HYPOTHESIZER about up to MAX-GROUPS evidence groups (one per tool-cmd)
   not yet hypothesized: skipped when the evidence key was asked before
   (across every hypothesis whatever its verdict, plus SKIP-KEYS: groups asked
   this process that yielded nothing) or when existing hypotheses already cite
   every report in it at its current sighting count. Each hypothesis is
   written parked for review. Returns {:asked [keys] :empty [keys that yielded
   nothing] :errors [{:key :tool :model :provider :reason :message}] :written
   [{:id :tool :title :lab-ready}]}. A group whose model call throws (a
   provider error, an empty or unparseable answer: :reason says which) is in
   :errors, never in :empty.

   Fails closed: when the read of the prior hypotheses or of the open reports
   is not a complete answer (a backend that times out answers an error map,
   not entries), nothing is asked. Treating that failed read as 'nothing
   hypothesized yet' is how one evidence key collected 9 hypotheses over
   three runs. The answer then carries :skipped with the failed read."
  ([store hypothesizer max-groups] (hypothesize! store hypothesizer max-groups #{}))
  ([store hypothesizer max-groups skip-keys]
   (let [hyps (ports/query-entries store {:tags [hyp/family-tag] :limit 1000})
         open (open-entries store 200)]
     (if-let [failed (cond (not (entries? hyps)) {:read :hypotheses :result hyps}
                           (not (entries? open)) {:read :open-reports :result open})]
       {:asked [] :empty [] :errors [] :written [] :skipped (update failed :result pr-str)}
       (let [seen    (into (set skip-keys) (hyp/evidence-keys hyps))
             groups  (take max-groups (hyp/group-evidence open seen
                                                          (hyp/covered-citations hyps)))
             results (mapv (fn [g] (ask-group store hypothesizer g)) groups)]
         {:asked   (mapv :key groups)
          :empty   (vec (for [[g r] (map vector groups results)
                              :when (and (not (:error r)) (empty? (:written r)))]
                          (:key g)))
          :errors  (into [] (keep :error) results)
          :written (into [] (mapcat :written) results)})))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def MemoryStore
  "The hive-spi memory port every fn here takes first. Generates a null store
   (holds nothing, writes nothing): a faithful port answer, so a generated
   call reaches every empty-store branch. Tests with data hand in their own
   stub record."
  [:fn {:error/message "should satisfy hive-spi.memory.ports/IMemoryStore"
        :gen/schema :nil
        :gen/fmap (fn [_] (reify ports/IMemoryStore
                            (add-entry! [_ _] nil)
                            (get-entry [_ _] nil)
                            (update-entry! [_ _ _] nil)
                            (query-entries [_ _] [])))}
   #(satisfies? ports/IMemoryStore %)])

(def StoreUnavailable
  "A read that failed: the store answered an error, so nothing was judged."
  [:map [:status [:= :store-unavailable]] [:read :keyword] [:message :string]
   [:error :any] [:result :string]])

(def RecordResult
  "What record! answers, one arm per outcome."
  [:multi {:dispatch :status}
   [:recorded [:map [:status [:= :recorded]] [:id :string] [:fingerprint s/Fingerprint] [:count [:= 1]]]]
   [:sighted [:map [:status [:= :sighted]] [:id :string] [:fingerprint s/Fingerprint] [:count :int]]]
   [:invalid [:map [:status [:= :invalid]] [:errors [:map-of :keyword [:sequential :string]]]]]
   [:not-written [:map [:status [:= :not-written]] [:result :any]]]
   [:store-unavailable StoreUnavailable]])

(def ResolveResult
  "What resolve! answers."
  [:multi {:dispatch :status}
   [:resolved [:map [:status [:= :resolved]] [:id :string] [:resolution [:maybe :keyword]]
               [:ref {:optional true} :string] [:branch {:optional true} :string]]]
   [:invalid [:map [:status [:= :invalid]] [:errors [:map-of :keyword [:vector :string]]]]]
   [:not-written [:map [:status [:= :not-written]] [:id :string] [:result :any]]]
   [:store-unavailable [:and StoreUnavailable [:map [:id :string]]]]])

(def ListOpenResult
  "What list-open answers."
  [:multi {:dispatch :status}
   [:ok [:map [:status [:= :ok]] [:rows [:vector s/SummaryRead]]]]
   [:no-store [:map [:status [:= :no-store]]]]
   [:store-unavailable StoreUnavailable]])

(m/=> read-failure [:=> [:cat :any] [:maybe [:map [:error :any] [:result :string]]]])
(m/=> list-open [:=> [:cat [:maybe MemoryStore] nat-int?] ListOpenResult])

(def HypothesizeResult
  [:map
   [:asked [:vector :string]]
   [:empty [:vector :string]]
   [:errors [:vector [:map [:key :string] [:tool [:maybe :string]] [:model [:maybe :string]]
                      [:provider [:maybe :string]] [:reason :keyword] [:message :string]]]]
   [:written [:vector [:map [:id :string] [:tool :string] [:title :string] [:lab-ready :boolean]]]]
   [:skipped {:optional true} [:map [:read [:enum :hypotheses :open-reports]] [:result :string]]]])

(m/=> find-by-fingerprint [:=> [:cat MemoryStore :string] [:maybe :map]])
(m/=> open-entries [:=> [:cat MemoryStore nat-int?] [:sequential :map]])
(m/=> record! [:=> [:cat MemoryStore :map] RecordResult])
(m/=> resolve! [:=> [:cat MemoryStore :string s/ResolveOpts] ResolveResult])
(m/=> active-store [:=> [:cat] [:maybe MemoryStore]])
(m/=> top-open [:function
                [:=> [:cat nat-int?] [:vector s/SummaryRead]]
                [:=> [:cat [:maybe MemoryStore] nat-int?] [:vector s/SummaryRead]]])
(m/=> pending-hypotheses [:function
                          [:=> [:cat nat-int?] [:vector :map]]
                          [:=> [:cat [:maybe MemoryStore] nat-int?] [:vector :map]]])
(m/=> hypothesize! [:function
                    [:=> [:cat MemoryStore hz/Hypothesizer nat-int?] HypothesizeResult]
                    [:=> [:cat MemoryStore hz/Hypothesizer nat-int? [:maybe [:set :string]]] HypothesizeResult]])

;; =============================================================================
;; Hypotheses
;; =============================================================================

(m/=> pending-count [:function
                     [:=> [:cat] [:map [:count nat-int?] [:at-least? :boolean]]]
                     [:=> [:cat [:maybe MemoryStore]] [:map [:count nat-int?] [:at-least? :boolean]]]])
