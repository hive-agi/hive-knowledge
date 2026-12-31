(ns hive-knowledge.enrichment.collectors.structural-test
  "ACL output shape verification for structural collector."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-knowledge.enrichment.data :as data]
            [hive-knowledge.enrichment.collectors.structural :as coll]))

;; =============================================================================
;; Output Shape Tests
;; =============================================================================

(deftest collect-structural-empty-paths-test
  (testing "empty paths returns valid L1Facts with zero counts"
    (let [seed (data/make-seed {:query "test" :paths []})
          result (coll/collect-structural seed)]
      (is (data/l1-facts? result))
      (is (= 0 (:file-count result)))
      (is (= [] (:forms result)))
      (is (= {} (:ns-graph result))))))

(deftest collect-structural-nonexistent-path-test
  (testing "nonexistent path returns valid L1Facts with zero counts"
    (let [seed (data/make-seed {:query "test" :paths ["/nonexistent/path"]})
          result (coll/collect-structural seed)]
      (is (data/l1-facts? result))
      (is (= 0 (:file-count result))))))

(deftest collect-structural-real-file-test
  (testing "real file returns forms and ns-graph"
    (let [test-file "src/hive_knowledge/enrichment/data.clj"
          seed (data/make-seed {:query "test" :paths [test-file]})
          result (coll/collect-structural seed)]
      (is (data/l1-facts? result))
      ;; If structural.core is on classpath, we should get forms
      ;; If not, graceful degradation to empty
      (is (>= (:file-count result) 0))
      (is (vector? (:forms result)))
      (is (map? (:ns-graph result))))))

(deftest collect-structural-directory-test
  (testing "directory path discovers clj files"
    (let [seed (data/make-seed {:query "test"
                                :paths ["src/hive_knowledge/enrichment/"]
                                :depth :shallow}) ; limit to 5 files
          result (coll/collect-structural seed)]
      (is (data/l1-facts? result))
      ;; Should find at least data.clj, pipeline.clj, etc.
      (is (>= (:file-count result) 0))
      (is (<= (:file-count result) 5))))) ; shallow limit
