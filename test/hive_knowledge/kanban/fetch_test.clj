;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.kanban.fetch-test
  "W4 IP-only auto-enrich kanban-fetch tests.

   FOSS bridge is injected via the `:kg-facade` port — pure DIP, no
   `with-redefs`, no compile-time edge into hive-mcp."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-knowledge.kanban.context-for-task.ports :as p]
            [hive-knowledge.kanban.fetch :as fetch]))

;; =============================================================================
;; Test doubles
;; =============================================================================

(defrecord FakeMemorySearch [hits]
  p/MemorySearch
  (search [_ _kws _scope] hits))

(defrecord FakeEnrichment []
  p/EnrichmentService
  (enrich [_ _paths _kws _scope] nil))

(defrecord InMemoryStore [calls]
  p/ContextStore
  (put-batch! [_ batch]
    (swap! calls conj batch)
    (into {} (map (fn [k] [k (str "ctx-" (name k))])) (keys batch))))

(defrecord NullKgGather []
  p/KgGather
  (gather [_ _ids _scope] {:nodes #{} :edges []}))

(defrecord MapKgFacade [entries]
  p/KgFacade
  (get-entry [_ id] (get entries id)))

(def sample-entry
  {:id      "task-42"
   :tags    ["kanban" "todo" "scope:project:hive-mcp" "priority-high"]
   :content {"task-type"   "kanban"
             "title"       "Refactor auth-middleware in src/auth/core.clj"
             "description" "Strip the legacy hook"
             "status"      "todo"
             "priority"    "high"}})

(defn ports
  ([] (ports {"task-42" sample-entry}))
  ([entry-map]
   {:memory-search (->FakeMemorySearch
                    [{:id "m-1" :type :note :preview "auth refactor" :tags ["auth"]}])
    :enrichment    (->FakeEnrichment)
    :context-store (->InMemoryStore (atom []))
    :kg-gather     (->NullKgGather)
    :kg-facade     (->MapKgFacade entry-map)}))

;; =============================================================================
;; entry->pipeline-input
;; =============================================================================

(deftest entry-to-pipeline-input-shape
  (let [input (fetch/entry->pipeline-input sample-entry "task-42")]
    (is (= "task-42" (:id input)))
    (is (= "Refactor auth-middleware in src/auth/core.clj" (:title input)))
    (is (= "scope:project:hive-mcp" (:scope input)))
    (is (vector? (:file-hints input)))))

(deftest entry-to-pipeline-input-keyword-keys
  (testing "Tolerates keyword keys in :content (FOSS inconsistency)"
    (let [entry-kw (assoc sample-entry :content {:title       "kw-title"
                                                 :description "kw-desc"})
          input    (fetch/entry->pipeline-input entry-kw "task-99")]
      (is (= "kw-title" (:title input)))
      (is (= "kw-desc"  (:description input))))))

;; =============================================================================
;; fetch-with-context — happy + error paths
;; =============================================================================

(deftest fetch-with-context-found
  (testing "Existing task → :ok with :task + :context"
    (let [res (fetch/fetch-with-context "task-42" (ports))]
      (is (r/ok? res))
      (let [v (:ok res)]
        (is (= sample-entry (:task v)))
        (is (some? (:context v)))
        (is (string? (:summary (:context v))))))))

(deftest fetch-with-context-not-found
  (let [res (fetch/fetch-with-context "missing" (ports {}))]
    (is (r/err? res))
    (is (= :kanban/task-not-found (:error res)))
    (is (= "missing" (:task-id res)))))

(deftest fetch-with-context-bad-input
  (let [res-nil (fetch/fetch-with-context nil (ports))
        res-num (fetch/fetch-with-context 42  (ports))]
    (is (r/err? res-nil))
    (is (= :ctx/empty-input (:error res-nil)))
    (is (r/err? res-num))
    (is (= :ctx/empty-input (:error res-num)))))

(deftest fetch-with-context-missing-port
  (testing "Missing :kg-facade port → :ctx/no-deps"
    (let [res (fetch/fetch-with-context "task-42" (dissoc (ports) :kg-facade))]
      (is (r/err? res))
      (is (= :ctx/no-deps (:error res))))))

(defrecord ThrowingStore []
  p/ContextStore
  (put-batch! [_ _b] (throw (RuntimeException. "store-boom"))))

(deftest fetch-with-context-pipeline-degrades
  (testing "Pipeline failure → :ok with :task + :context-error (graceful)"
    (let [bad-ports (assoc (ports) :context-store (->ThrowingStore))
          res       (fetch/fetch-with-context "task-42" bad-ports)]
      (is (r/ok? res))
      (let [v (:ok res)]
        (is (= sample-entry (:task v)))
        (is (some? (:context-error v)))
        (is (= :ctx/store-failed (:error (:context-error v))))))))

;; =============================================================================
;; fetch-batch-with-context — partial failure
;; =============================================================================

(deftest fetch-batch-partial
  (testing "Mix of found + missing tasks — siblings still resolve"
    (let [entry-map {"good-1" (assoc sample-entry :id "good-1")
                     "good-2" (assoc sample-entry :id "good-2")}
          res       (fetch/fetch-batch-with-context
                     ["good-1" "missing" "good-2"]
                     (ports entry-map))]
      (is (r/ok? res))
      (let [{:keys [results errors stats]} (:ok res)]
        (is (= 3 (:total stats)))
        (is (= 2 (:ok-count stats)))
        (is (= 1 (:err-count stats)))
        (is (contains? results "good-1"))
        (is (contains? results "good-2"))
        (is (= :kanban/task-not-found (:error (get errors "missing"))))))))

(deftest fetch-batch-empty
  (let [res (fetch/fetch-batch-with-context [] (ports))]
    (is (r/err? res))
    (is (= :ctx/empty-input (:error res)))))

;; =============================================================================
;; Unwrap helper
;; =============================================================================

(deftest unwrap-fetch-shape
  (testing "ok branch surfaces :task + :context"
    (let [m (fetch/unwrap-fetch (fetch/fetch-with-context "task-42" (ports)))]
      (is (= sample-entry (:task m)))
      (is (some? (:context m)))))
  (testing "err branch surfaces :error"
    (let [m (fetch/unwrap-fetch (fetch/fetch-with-context nil (ports)))]
      (is (= :ctx/empty-input (:error m))))))
