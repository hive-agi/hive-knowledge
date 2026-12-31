(ns hive-knowledge.test-kg-isolation-test
  "A test JVM of this repository resolves an in-memory KG backend when a test
   reaches the KG without a store fixture, so no test opens a datahike or
   datalevin file store it did not create."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.knowledge-graph.connection.detect :as detect]))

(deftest the-test-alias-pins-the-in-memory-kg-backend
  (testing "the :test alias sets hive.kg.backend, which outranks every other source"
    (is (= "datascript" (System/getProperty "hive.kg.backend"))))
  (testing "backend detection answers it, whatever .hive-project.edn or config.edn say"
    (is (= :datascript (detect/detect-backend)))))
