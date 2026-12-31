(ns hive-knowledge.done-archive.norms-test
  "Tests for norms-based schema migration in done-archive.

   Verifies that done-archive norms:
   - Apply cleanly on a fresh in-memory DB
   - Are idempotent (apply twice without error)
   - Support data roundtrip after application
   - Correctly register cardinality/many and unique attrs"
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.test-support.mem-store :as ms]))

;; =============================================================================
;; In-Memory DB Helpers
;; =============================================================================

(defn- fresh-conn [] (ms/open!))

(defn- release-conn [conn] (ms/destroy! conn))

;; =============================================================================
;; Done-Archive Store Norms
;; =============================================================================

(deftest done-archive-norms-apply-on-fresh-db-test
  (testing "Done-archive norms apply cleanly on fresh in-memory DB"
    (let [conn (fresh-conn)]
      (try
        (ms/ensure-norms! conn "hive_knowledge/norms/done-archive")
        (let [schema (ms/schema conn)]
          (is (some? (schema :done-task/id))
              ":done-task/id should be in schema")
          (is (= :db.unique/identity
                 (:db/unique (schema :done-task/id)))
              ":done-task/id should have unique/identity")
          (is (some? (schema :done-task/files))
              ":done-task/files should be in schema")
          (is (= :db.cardinality/many
                 (:db/cardinality (schema :done-task/files)))
              ":done-task/files should have cardinality/many")
          (is (some? (schema :task-edge/id))
              ":task-edge/id should be in schema")
          (is (some? (schema :milestone/id))
              ":milestone/id should be in schema"))
        (finally
          (release-conn conn))))))

(deftest done-archive-norms-idempotent-test
  (testing "Done-archive norms are idempotent"
    (let [conn (fresh-conn)]
      (try
        (ms/ensure-norms! conn "hive_knowledge/norms/done-archive")
        (ms/ensure-norms! conn "hive_knowledge/norms/done-archive")
        (is true "Second application should succeed without error")
        (finally
          (release-conn conn))))))

(deftest done-archive-norms-data-roundtrip-test
  (testing "Data roundtrip works after done-archive norms"
    (let [conn (fresh-conn)]
      (try
        (ms/ensure-norms! conn "hive_knowledge/norms/done-archive")
        (let [task-id (str "test-task-" (random-uuid))]
          (ms/transact! conn {:tx-data [{:done-task/id task-id
                                       :done-task/title "Test task"
                                       :done-task/scope "test-project"}]})
          (let [results (ms/q '[:find ?title .
                               :in $ ?tid
                               :where
                               [?e :done-task/id ?tid]
                               [?e :done-task/title ?title]]
                             conn task-id)]
            (is (= "Test task" results))))
        (finally
          (release-conn conn))))))

(deftest done-archive-norms-cardinality-many-test
  (testing "Cardinality/many attrs work after norms"
    (let [conn (fresh-conn)]
      (try
        (ms/ensure-norms! conn "hive_knowledge/norms/done-archive")
        (let [task-id (str "cm-test-" (random-uuid))]
          (ms/transact! conn {:tx-data [{:done-task/id task-id
                                       :done-task/title "Multi-file task"
                                       :done-task/files #{"src/a.clj" "src/b.clj"}}]})
          (let [entity (ms/pull conn '[*] [:done-task/id task-id])
                files (:done-task/files entity)]
            (is (= #{"src/a.clj" "src/b.clj"} (set files)))))
        (finally
          (release-conn conn))))))

;; =============================================================================
;; KG Extension Norms (done-archive + synthetic + disc schemas on KG DB)
;; =============================================================================

(deftest kg-extension-norms-apply-test
  (testing "hive-knowledge KG extension norms apply on fresh DB"
    (let [conn (fresh-conn)]
      (try
        ;; Apply hive-mcp base norms first (ordering guarantee)
        (ms/ensure-norms! conn "hive_mcp/norms/kg")
        ;; Then hive-knowledge extensions
        (ms/ensure-norms! conn "hive_knowledge/norms/kg")
        (let [schema (ms/schema conn)]
          ;; done-archive KG attrs
          (is (some? (schema :task/id))
              ":task/id should be in schema")
          (is (= :db.unique/identity
                 (:db/unique (schema :task/id)))
              ":task/id should have unique/identity")
          ;; synthetic attrs
          (is (some? (schema :kg-synthetic/id))
              ":kg-synthetic/id should be in schema")
          (is (= :db.cardinality/many
                 (:db/cardinality (schema :kg-synthetic/members)))
              ":kg-synthetic/members should have cardinality/many")
          ;; disc attrs
          (is (some? (schema :disc/path))
              ":disc/path should be in schema")
          (is (= :db.unique/identity
                 (:db/unique (schema :disc/path)))
              ":disc/path should have unique/identity"))
        (finally
          (release-conn conn))))))
