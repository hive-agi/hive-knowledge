;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.kanban.context-for-task.events.pipeline-test
  "W3 interceptor pipeline tests — reorder, drop, event emission."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-knowledge.kanban.context-for-task.ports :as p]
            [hive-knowledge.kanban.context-for-task.events.pipeline :as pipeline]))

;; =============================================================================
;; Test doubles
;; =============================================================================

(defrecord FakeMemorySearch [hits]
  p/MemorySearch
  (search [_ _kws _scope] hits))

(defrecord FakeEnrichment [result]
  p/EnrichmentService
  (enrich [_ _paths _kws _scope] result))

(defrecord InMemoryStore [calls]
  p/ContextStore
  (put-batch! [_ batch]
    (swap! calls conj batch)
    (into {} (map (fn [k] [k (str "ctx-" (name k))])) (keys batch))))

(defrecord NullKgGather []
  p/KgGather
  (gather [_ _ids _scope] {:nodes #{} :edges []}))

(defn ports
  []
  {:memory-search (->FakeMemorySearch [{:id "m-1" :type :note :preview "auth refactor"}])
   :enrichment    (->FakeEnrichment nil)
   :context-store (->InMemoryStore (atom []))
   :kg-gather     (->NullKgGather)})

(def sample-task
  {:id          "t-1"
   :title       "Refactor auth in src/auth/core.clj"
   :description "Strip legacy hook"
   :scope       "scope:project:hive-mcp"
   :file-hints  []})

;; =============================================================================
;; Default pipeline — happy path
;; =============================================================================

(deftest default-pipeline-success
  (let [res (pipeline/run (ports) sample-task)]
    (is (r/ok? res))
    (let [result (:ok res)
          ctx    (:ctx (meta res))]
      (is (string? (:summary result)))
      (is (= ["m-1"] (:kg-node-ids result)))
      (is (some? (:events ctx)))
      (is (some? (:timings ctx))))))

(deftest emits-one-pair-of-events-per-step
  (let [res    (pipeline/run (ports) sample-task)
        ctx    (:ctx (meta res))
        evs    (:events ctx)
        steps  pipeline/default-pipeline-steps]
    (is (= (count steps)
           (count (filter #(= :context/step-started (first %)) evs))))
    (is (= (count steps)
           (count (filter #(= :context/step-completed (first %)) evs))))
    (is (zero?
         (count (filter #(= :context/step-failed (first %)) evs))))))

(deftest event-ordering-matches-pipeline
  (let [res   (pipeline/run (ports) sample-task)
        ctx   (:ctx (meta res))
        starts (->> (:events ctx)
                    (filter #(= :context/step-started (first %)))
                    (map (comp :step second)))]
    (is (= pipeline/default-pipeline-steps (vec starts)))))

;; =============================================================================
;; Reorder pipeline — same outcome
;; =============================================================================

(deftest reorder-preserves-result
  (testing "Swapping :enrich-files / :search-memory order still produces a valid result"
    (let [reordered [:extract-keywords
                     :enrich-files
                     :search-memory
                     :compute-kg-subgraph
                     :rank
                     :store
                     :render]
          res-default (pipeline/run (ports) sample-task)
          res-swapped (pipeline/run (ports) sample-task reordered)]
      (is (r/ok? res-default))
      (is (r/ok? res-swapped))
      ;; Same task produces same kg-node-ids regardless of ordering
      (is (= (:kg-node-ids (:ok res-default))
             (:kg-node-ids (:ok res-swapped)))))))

;; =============================================================================
;; Drop interceptor — graceful degradation
;; =============================================================================

(deftest drop-enrich-ok
  (testing "Dropping :enrich-files leaves Enrichment nil but result is still :ok"
    (let [shorter [:extract-keywords
                   :search-memory
                   :rank
                   :store
                   :render]
          res     (pipeline/run (ports) sample-task shorter)]
      (is (r/ok? res))
      (let [result (:ok res)]
        (is (false? (:enriched? (:stats result))))))))

(deftest drop-kg-subgraph-ok
  (testing "Dropping :compute-kg-subgraph leaves no shared subgraph but result still :ok"
    (let [shorter [:extract-keywords
                   :search-memory
                   :enrich-files
                   :rank
                   :store
                   :render]
          res     (pipeline/run (ports) sample-task shorter)]
      (is (r/ok? res)))))

;; =============================================================================
;; Failure short-circuit
;; =============================================================================

(defrecord ThrowingStore []
  p/ContextStore
  (put-batch! [_ _b] (throw (RuntimeException. "store-boom"))))

(deftest store-failure-shortcircuits-render
  (testing "Store failure surfaces ContextError and skips render"
    (let [bad-ports (assoc (ports) :context-store (->ThrowingStore))
          res       (pipeline/run bad-ports sample-task)]
      (is (r/err? res))
      (is (= :ctx/store-failed (:error res)))
      (let [ctx     (:ctx (meta res))
            ev-keys (->> (:events ctx)
                         (map first)
                         set)]
        (is (contains? ev-keys :context/step-failed))
        ;; render should NOT have started after store failed
        (is (not (some #(and (= :context/step-started (first %))
                             (= :render (:step (second %))))
                       (:events ctx))))))))

(deftest unknown-step-throws
  (is (thrown? clojure.lang.ExceptionInfo
               (pipeline/pipeline [:no-such-step]))))
