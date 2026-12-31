;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.ranking.fuse-test
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-knowledge.graph-algos.ranking.fuse :as fuse]))

(deftest empty-scores-error
  (testing "Empty scored-nodes returns error"
    (is (= :empty-scores (:error (fuse/rank {} {:query-tags #{}}))))
    (is (= :empty-scores (:error (fuse/rank nil {:query-tags #{}}))))))

(deftest base-score-passthrough
  (testing "Without context signals, fused score scales with base"
    (let [{:keys [ok]} (fuse/rank {"a" 0.5 "b" 0.3 "c" 0.1}
                                  {:tags-by-id    {}
                                   :helpful-by-id {}
                                   :recency-by-id {}
                                   :query-tags    #{}})]
      ;; helpful=0 → log1p(0)=0 → all fused scores = 0; preserves order via sort
      (is (= ["a" "b" "c"] (mapv :id ok))
          "Order should be by base score even when fused is 0"))))

(deftest tag-overlap-boosts-score
  (testing "Nodes whose tags overlap query rank higher"
    (let [scores  {"a" 0.5 "b" 0.5}
          context {:tags-by-id    {"a" #{"clojure" "kg"}
                                   "b" #{"unrelated"}}
                   :helpful-by-id {"a" 1 "b" 1}
                   :recency-by-id {"a" 1.0 "b" 1.0}
                   :query-tags    #{"clojure" "kg"}}
          {:keys [ok]} (fuse/rank scores context)]
      (is (= "a" (:id (first ok)))
          "Tag-overlapping node should rank first"))))

(deftest helpful-amplifies
  (testing "Higher helpful counts pull up fused score"
    (let [scores  {"a" 0.5 "b" 0.5}
          context {:tags-by-id    {}
                   :helpful-by-id {"a" 100 "b" 1}
                   :recency-by-id {"a" 1.0 "b" 1.0}
                   :query-tags    #{}}
          {:keys [ok]} (fuse/rank scores context)]
      (is (= "a" (:id (first ok)))))))

(deftest result-shape
  (testing "Each ranked entry carries id, score, base, explain"
    (let [{:keys [ok]} (fuse/rank {"a" 0.5}
                                  {:tags-by-id    {"a" #{"x"}}
                                   :helpful-by-id {"a" 5}
                                   :recency-by-id {"a" 0.8}
                                   :query-tags    #{"x"}})]
      (is (= 1 (count ok)))
      (let [e (first ok)]
        (is (contains? e :id))
        (is (contains? e :base))
        (is (contains? e :score))
        (is (contains? e :explain))))))

(defn feature-contract
  [{:keys [scores context]}]
  (let [entries (:ok (fuse/rank scores context))]
    {:order (mapv :id entries)
     :scores (mapv :score entries)
     :explain (mapv :explain entries)}))

(deftrifecta normalized-graph-features
  hive-knowledge.graph-algos.ranking.fuse-test/feature-contract
  {:cases {:legacy {:scores {"a" 1.0} :context {:helpful-by-id {"a" 1}}}
           :both {:scores {"a" 1.0 "b" 1.0}
                  :context {:helpful-by-id {"a" 1 "b" 1}
                            :synth/betweenness {"a" 1.0 "b" 0.0}
                            :synth/hits-auth {"a" 0.5 "b" 0.0}}}
           :missing {:scores {"a" 1.0 "b" 1.0}
                     :context {:helpful-by-id {"a" 1 "b" 1}
                               :synth/hits-auth {"a" 0.2}}}}
   :gen (gen/elements [{:scores {"a" 1.0}
                        :context {:helpful-by-id {"a" 1}}}
                       {:scores {"a" 1.0 "b" 1.0}
                        :context {:helpful-by-id {"a" 1 "b" 1}
                                  :synth/betweenness {"a" 0.75}
                                  :synth/hits-auth {"a" 0.5}}}])
   :pred (fn [{:keys [scores explain]}]
           (and (every? #(<= 0.0 %) scores)
                (every? #(or (nil? (:betweenness %)) (<= 0.0 (:betweenness %) 1.0)) explain)
                (every? #(or (nil? (:hits-auth %)) (<= 0.0 (:hits-auth %) 1.0)) explain)))
   :num-tests 40
   :mutations [["negative-score" (fn [_] {:order [] :scores [-1.0] :explain []})]
               ["invalid-feature" (fn [_] {:order ["a"] :scores [1.0] :explain [{:hits-auth 2.0}]})]]
   :assert (fn []
             (let [base (feature-contract {:scores {"a" 1.0}
                                           :context {:helpful-by-id {"a" 1}}})
                   boosted (feature-contract {:scores {"a" 1.0 "b" 1.0}
                                               :context {:helpful-by-id {"a" 1 "b" 1}
                                                         :synth/betweenness {"a" 1.0}
                                                         :synth/hits-auth {"a" 0.5}}})]
               (is (= (* 3.0 (first (:scores base))) (first (:scores boosted))))
               (is (= ["a" "b"] (:order boosted)))
               (is (= {:betweenness 1.0 :hits-auth 0.5}
                      (select-keys (first (:explain boosted)) [:betweenness :hits-auth])))))})
