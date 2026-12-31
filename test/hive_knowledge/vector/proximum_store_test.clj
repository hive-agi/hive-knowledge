(ns hive-knowledge.vector.proximum-store-test
  "Facets for hive-knowledge.vector.proximum-store over its `m/=>` contracts.

   No embedding provider is on the test classpath, so indexing degrades and
   searches answer []. reindex-from-datahike! is NOT exercised: it opens the
   done-archive Datahike store at its configured (production) path; its
   contract is falsified through done-archive-test, which swaps in an
   in-memory connection."
  (:require [clojure.test :refer [deftest is]]
            [hive-knowledge.vector.proximum-store :as pxs]
            [hive-knowledge.vector.schema :as vs]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(hst/deftrifecta-from-schema index-done-task-law
  hive-knowledge.vector.proximum-store/index-done-task!
  {:in        [:cat [:map
                     [:id [:string {:min 1}]]
                     [:title [:maybe :string]]
                     [:scope [:maybe :string]]
                     [:files [:vector :string]]]]
   :out       vs/IndexResult
   :rel       (fn [_ out] (and (false? (:indexed out))
                               (contains? #{"embedding-failed" "proximum-unavailable"}
                                          (:reason out))))
   :num-tests 50})

(hst/deftrifecta-from-schema search-done-tasks-law
  hive-knowledge.vector.proximum-store/search-done-tasks
  {:in        [:cat :string [:? [:maybe [:map [:k {:optional true} [:int {:min 1 :max 20}]]]]]]
   :out       [:vector vs/DistanceHit]
   :rel       (fn [_ out] (= [] out))
   :num-tests 50})

(hst/deftrifecta-from-schema stats-law
  hive-knowledge.vector.proximum-store/stats
  {:in        [:cat]
   :out       vs/IndexStats
   ;; the done-archive index is sized smaller than the memory index
   :rel       (fn [_ out] (and (= 384 (:dim out)) (= 50000 (:capacity out))))
   :num-tests 20})

(deftest-golden degraded-surface-golden
  "test/golden/vector/proximum-store-degraded.edn"
  {:index  (pxs/index-done-task! {:id "t-1" :title "KG refactor" :scope "hive" :files ["a.clj"]})
   :search (pxs/search-done-tasks "KG refactor" {:k 3})
   :stats  (select-keys (pxs/stats) [:dim :capacity])})

(deftest index-does-not-count-failures-test
  (let [before (:indexed-count (pxs/stats))]
    (pxs/index-done-task! {:id "t-2" :title "x"})
    (is (= before (:indexed-count (pxs/stats))))))
