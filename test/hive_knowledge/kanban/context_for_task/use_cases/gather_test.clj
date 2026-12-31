;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.kanban.context-for-task.use-cases.gather-test
  "W2 railway tests — failing ports surface typed ContextError;
   batch surfaces partial failures without aborting siblings."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-knowledge.kanban.context-for-task.events.pipeline :as pipeline]
            [hive-knowledge.kanban.context-for-task.ports :as p]
            [hive-knowledge.kanban.context-for-task.use-cases.gather :as gather]))

;; =============================================================================
;; Test doubles
;; =============================================================================

(defrecord FakeMemorySearch [hits]
  p/MemorySearch
  (search [_ _kws _scope] hits))

(defrecord ThrowingMemorySearch [msg]
  p/MemorySearch
  (search [_ _kws _scope] (throw (RuntimeException. msg))))

(defrecord SlowMemorySearch [delay-ms hits]
  p/MemorySearch
  (search [_ _kws _scope]
    (Thread/sleep delay-ms)
    hits))

(defrecord FakeEnrichment [result]
  p/EnrichmentService
  (enrich [_ _paths _kws _scope] result))

(defrecord ThrowingEnrichment []
  p/EnrichmentService
  (enrich [_ _paths _kws _scope] (throw (RuntimeException. "enrich-boom"))))

(defrecord InMemoryStore [calls]
  p/ContextStore
  (put-batch! [_ batch]
    (swap! calls conj batch)
    (into {} (map (fn [k] [k (str "ctx-" (name k))])) (keys batch))))

(defrecord ThrowingStore []
  p/ContextStore
  (put-batch! [_ _batch] (throw (RuntimeException. "store-boom"))))

(defrecord FakeKgGather [graph]
  p/KgGather
  (gather [_ _ids _scope] graph))

(defn ports-with
  [overrides]
  (merge {:memory-search (->FakeMemorySearch [])
          :enrichment    (->FakeEnrichment nil)
          :context-store (->InMemoryStore (atom []))
          :kg-gather     (->FakeKgGather {:nodes #{} :edges []})}
         overrides))

(def sample-task
  {:id          "t-1"
   :title       "Refactor auth-middleware in src/auth/core.clj"
   :description "Strip the legacy hook in #cleanup mode"
   :scope       "scope:project:hive-mcp"
   :file-hints  []})

;; =============================================================================
;; gather-one — happy path
;; =============================================================================

(deftest gather-one-happy
  (testing "Empty memory + nil enrichment → ok with empty result"
    (let [res (gather/gather-one (ports-with {}) sample-task)]
      (is (r/ok? res))
      (let [v (:ok res)]
        (is (= [] (:kg-node-ids v)))
        (is (string? (:summary v)))
        (is (zero? (count (:kg-node-ids v)))))))
  (testing "With memory hits → ranked entries flow through"
    (let [hits [{:id "m-1" :type :note :tags ["auth"] :preview "auth middleware refactor" :distance 0.2}
                {:id "m-2" :type :decision :tags []     :preview "unrelated"               :distance 0.5}]
          res  (gather/gather-one
                (ports-with {:memory-search (->FakeMemorySearch hits)})
                sample-task)]
      (is (r/ok? res))
      (let [v (:ok res)]
        (is (pos? (:memory-count (:stats v))))
        (is (= 2 (count (:kg-node-ids v))))))))

;; =============================================================================
;; gather-one — failure variants
;; =============================================================================

(deftest gather-one-empty-input
  (testing "Nil task → :ctx/empty-input"
    (let [res (gather/gather-one (ports-with {}) nil)]
      (is (r/err? res))
      (is (= :ctx/empty-input (:error res))))))

(deftest gather-one-search-throws-rescued
  (testing "Search exceptions are rescued to empty hits (graceful)"
    (let [res (gather/gather-one
               (ports-with {:memory-search (->ThrowingMemorySearch "search-boom")})
               sample-task)]
      ;; Adapter rescue path treats throw as nil → ok with empty results
      (is (r/ok? res)))))

(deftest gather-one-search-times-out
  (testing "Search future exceeding deref budget → :ctx/timeout"
    (with-redefs [pipeline/step-deref-ms 50]
      (let [res (gather/gather-one
                 (ports-with {:memory-search (->SlowMemorySearch 500 [])})
                 sample-task)]
        (is (r/err? res))
        (is (= :ctx/timeout (:error res)))
        (is (= :search-memory (:step res)))))))

(deftest gather-one-store-throws
  (testing "Store throwing surfaces :ctx/store-failed"
    ;; Need at least one memory hit so the batch is non-empty and store is invoked.
    (let [hits [{:id "m-1" :type :note :preview "auth refactor" :tags ["auth"]}]
          res (gather/gather-one
               (ports-with {:memory-search (->FakeMemorySearch hits)
                            :context-store (->ThrowingStore)})
               sample-task)]
      (is (r/err? res))
      (is (= :ctx/store-failed (:error res))))))

;; =============================================================================
;; gather-batch — partial failure
;; =============================================================================

(defrecord PerTaskMemorySearch [task->hits-or-throw]
  p/MemorySearch
  (search [_ keywords _scope]
    (let [trigger (first keywords)
          v       (get task->hits-or-throw trigger)]
      (cond
        (= v :throw) (throw (RuntimeException. "per-task-boom"))
        (nil? v)     []
        :else        v))))

(deftest gather-batch-partial-failure
  (testing "One task store-fails; siblings still complete"
    (let [calls (atom [])
          ;; Store throws only when task-id == "bad"
          flaky-store (reify p/ContextStore
                        (put-batch! [_ batch]
                          (let [tags (->> batch vals (mapcat :tags) set)]
                            (if (contains? tags "bad")
                              (throw (RuntimeException. "store-boom"))
                              (do (swap! calls conj batch)
                                  (into {} (map (fn [k] [k "ok"])) (keys batch)))))))
          ports (ports-with {:context-store flaky-store
                             :memory-search (->FakeMemorySearch
                                             [{:id "m-1" :type :note :preview "x"}])})
          tasks [{:id "good-1" :title "alpha analysis" :description ""}
                 {:id "bad"    :title "beta analysis"  :description ""}
                 {:id "good-2" :title "gamma analysis" :description ""}]
          res   (gather/gather-batch ports {:tasks tasks
                                            :scope "scope:project:test"
                                            :file-hints []})]
      (is (r/ok? res))
      (let [{:keys [results errors stats]} (:ok res)]
        (is (= 3 (:total stats)))
        (is (= 2 (:ok-count stats)))
        (is (= 1 (:err-count stats)))
        (is (contains? results "good-1"))
        (is (contains? results "good-2"))
        (is (contains? errors "bad"))
        (is (= :ctx/store-failed (:error (get errors "bad"))))))))

(deftest gather-batch-empty-input
  (testing "Empty :tasks → :ctx/empty-input"
    (let [res (gather/gather-batch (ports-with {}) {:tasks [] :scope "s"})]
      (is (r/err? res))
      (is (= :ctx/empty-input (:error res))))))

;; =============================================================================
;; Façade unwrap
;; =============================================================================

(deftest unwrap-one-ok
  (let [res (gather/gather-one (ports-with {}) sample-task)
        m   (gather/unwrap-one res)]
    (is (map? m))
    (is (contains? m :summary))
    (is (contains? m :token-estimate))
    (is (vector? (:kg-node-ids m)))))

(deftest unwrap-one-err-shape
  (let [m (gather/unwrap-one (gather/gather-one (ports-with {}) nil))]
    (is (= "" (:summary m)))
    (is (= [] (:kg-node-ids m)))
    (is (= :ctx/empty-input (get-in m [:stats :error])))))
