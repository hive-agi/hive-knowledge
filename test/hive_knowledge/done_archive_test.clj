;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.done-archive-test
  "Tests for done-archive CRUD operations.

   Tests use an in-memory store (test-support.mem-store) for isolated DB state.
   Verifies: archiving, querying, task edges, milestones, recent completions."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-knowledge.done-archive :as da]
            [hive-knowledge.test-support.mem-store :as ms]))

;; =============================================================================
;; Fixtures — In-memory store with done-archive norms
;; =============================================================================

(defn done-archive-fixture
  "In-memory store with done-archive norms swapped into conn-atom; prior conn restored. Never opens the real store path."
  [f]
  (let [conn-atom @(resolve 'hive-knowledge.done-archive/conn-atom)
        prior @conn-atom
        conn (ms/open!)]
    (ms/ensure-norms! conn "hive_knowledge/norms/done-archive")
    (reset! conn-atom conn)
    (try
      (f)
      (finally
        (reset! conn-atom prior)
        (ms/destroy! conn)))))

(use-fixtures :each done-archive-fixture)

;; =============================================================================
;; Archive Tests
;; =============================================================================

(deftest test-archive-done-task-basic
  (testing "Basic task archival succeeds"
    (let [result (da/archive-done-task!
                  {:id "task-001"
                   :title "Fix the bug"
                   :scope "hive-mcp"
                   :agent-id "ling-alpha"}
                  {:dual-write? false})]
      (is (:archived result))
      (is (= "task-001" (:task-id result))))))

(deftest test-archive-done-task-with-all-fields
  (testing "Task with all optional fields archives correctly"
    (let [result (da/archive-done-task!
                  {:id "task-002"
                   :title "Implement feature X"
                   :scope "hive-mcp"
                   :agent-id "ling-beta"
                   :session-id "session-abc"
                   :files ["src/foo.clj" "test/foo_test.clj"]
                   :tags ["feature" "priority-high"]
                   :duration-ms 300000
                   :context "Completed as part of sprint 3"}
                  {:dual-write? false})]
      (is (:archived result)))))

(deftest test-archive-generates-id-when-missing
  (testing "Task without :id gets a generated UUID"
    (let [result (da/archive-done-task!
                  {:title "No ID task"
                   :scope "test-project"}
                  {:dual-write? false})]
      (is (:archived result))
      (is (string? (:task-id result))))))

;; =============================================================================
;; Query Tests
;; =============================================================================

(deftest test-query-done-tasks-empty
  (testing "Empty archive returns empty vector"
    (is (= [] (da/query-done-tasks)))))

(deftest test-query-done-tasks-by-scope
  (testing "Scope filter returns only matching tasks"
    (da/archive-done-task! {:id "t1" :title "Task 1" :scope "proj-a"} {:dual-write? false})
    (da/archive-done-task! {:id "t2" :title "Task 2" :scope "proj-b"} {:dual-write? false})
    (da/archive-done-task! {:id "t3" :title "Task 3" :scope "proj-a"} {:dual-write? false})
    (let [results (da/query-done-tasks {:scope "proj-a"})]
      (is (= 2 (count results)))
      (is (every? #(= "proj-a" (:done-task/scope %)) results)))))

(deftest test-query-done-tasks-by-agent
  (testing "Agent filter returns only matching tasks"
    (da/archive-done-task! {:id "t4" :title "Task 4" :scope "p" :agent-id "alpha"} {:dual-write? false})
    (da/archive-done-task! {:id "t5" :title "Task 5" :scope "p" :agent-id "beta"} {:dual-write? false})
    (let [results (da/query-done-tasks {:agent-id "alpha"})]
      (is (= 1 (count results)))
      (is (= "alpha" (:done-task/agent-id (first results)))))))

(deftest test-query-done-tasks-limit
  (testing "Limit caps results"
    (doseq [i (range 10)]
      (da/archive-done-task! {:id (str "tl-" i) :title (str "Task " i) :scope "p"}
                             {:dual-write? false}))
    (let [results (da/query-done-tasks {:limit 3})]
      (is (<= (count results) 3)))))

(deftest test-task-count
  (testing "task-count returns correct count"
    (da/archive-done-task! {:id "tc-1" :title "T1" :scope "a"} {:dual-write? false})
    (da/archive-done-task! {:id "tc-2" :title "T2" :scope "b"} {:dual-write? false})
    (da/archive-done-task! {:id "tc-3" :title "T3" :scope "a"} {:dual-write? false})
    (is (= 3 (da/task-count)))
    (is (= 2 (da/task-count {:scope "a"})))))

;; =============================================================================
;; Recent Completions Tests
;; =============================================================================

(deftest test-recent-completions
  (testing "Recent completions returns tasks from the last N days"
    (da/archive-done-task! {:id "recent-1" :title "Recent task" :scope "p"} {:dual-write? false})
    (let [results (da/recent-completions {:days 1})]
      (is (= 1 (count results)))
      (is (= "recent-1" (:done-task/id (first results)))))))

(deftest test-recent-completions-scoped
  (testing "Recent completions respects scope filter"
    (da/archive-done-task! {:id "rc-1" :title "T1" :scope "proj-a"} {:dual-write? false})
    (da/archive-done-task! {:id "rc-2" :title "T2" :scope "proj-b"} {:dual-write? false})
    (let [results (da/recent-completions {:scope "proj-a" :days 1})]
      (is (= 1 (count results))))))

;; =============================================================================
;; Task Edge Tests
;; =============================================================================

(deftest test-archive-task-edge
  (testing "Create edge between two done tasks"
    (da/archive-done-task! {:id "e-t1" :title "Task A" :scope "p"} {:dual-write? false})
    (da/archive-done-task! {:id "e-t2" :title "Task B" :scope "p"} {:dual-write? false})
    (let [result (da/archive-task-edge! {:from "e-t1"
                                         :to "e-t2"
                                         :relation :depends-on
                                         :created-by "test"
                                         :confidence 0.9})]
      (is (:created result))
      (is (string? (:edge-id result))))))

(deftest test-archive-task-edge-rejects-bad-input
  (testing "unknown relation"
    (let [r (da/archive-task-edge! {:from "a" :to "b" :relation :blocks})]
      (is (false? (:created r)))
      (is (re-find #"Invalid relation" (:error r)))))
  (testing "missing endpoints or relation"
    (doseq [e [{:to "b" :relation :depends-on}
               {:from "a" :relation :depends-on}
               {:from "a" :to "b"}
               {}]]
      (is (false? (:created (da/archive-task-edge! e))) (pr-str e))))
  (testing "confidence defaults to 1.0"
    (let [{:keys [edge-id]} (da/archive-task-edge! {:from "a" :to "b" :relation :refines})
          conn @@(resolve 'hive-knowledge.done-archive/conn-atom)]
      (is (= 1.0 (:task-edge/confidence (ms/pull conn '[*] [:task-edge/id edge-id])))))))

;; =============================================================================
;; Milestone Tests
;; =============================================================================

(deftest test-create-milestone
  (testing "Create a milestone"
    (let [result (da/create-milestone! {:name "v1.0"
                                        :scope "hive-mcp"
                                        :description "First release"
                                        :status :active})]
      (is (:created result))
      (is (string? (:milestone-id result))))))

(deftest test-milestone-progress-empty
  (testing "Nonexistent milestone returns zero progress"
    (let [result (da/milestone-progress "nonexistent")]
      (is (= "nonexistent" (:milestone-id result)))
      (is (nil? (:name result)))
      (is (= 0 (:task-count result))))))

(deftest test-milestone-with-linked-tasks
  (testing "Milestone with linked tasks shows correct progress"
    (let [ms (da/create-milestone! {:name "Sprint 1" :scope "p"})
          ms-id (:milestone-id ms)]
      (da/archive-done-task! {:id "ms-t1" :title "T1" :scope "p"} {:dual-write? false})
      (da/archive-done-task! {:id "ms-t2" :title "T2" :scope "p"} {:dual-write? false})
      (da/link-task-to-milestone! ms-id "ms-t1")
      (da/link-task-to-milestone! ms-id "ms-t2")
      (let [progress (da/milestone-progress ms-id)]
        (is (= "Sprint 1" (:name progress)))
        (is (= 2 (:task-count progress)))))))

;; =============================================================================
;; Health Check Tests
;; =============================================================================

(deftest test-healthy
  (testing "healthy? returns true when connected"
    (is (da/healthy?))))
