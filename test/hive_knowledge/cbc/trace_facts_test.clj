(ns hive-knowledge.cbc.trace-facts-test
  "The shape of the trace facts: plain maps joined by value."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.cbc.trace :as trace]
            [hive-knowledge.cbc.trace-test :as tt]
            [hive-domain.lower.inductive :as inductive]))

(defn- fact
  "The fact of `facts` whose identity attribute `k` is `id`."
  [facts k id]
  (first (filter #(= id (get % k)) facts)))

(deftest facts-join-by-value
  (let [facts (trace/facts-of tt/artifact tt/bundle tt/requirements)
        capacity (partial inductive/obligation-id :outbound/message :outbound/capacity)
        init (capacity ["init"])
        step (capacity ["step" :outbound/start-send 1])]
    (testing "a fact is a plain map: no tempid, no ref attribute"
      (is (not-any? :db/id facts))
      (is (empty? (filter (comp #{:db.type/ref} :db/valueType val) trace/schema))))
    (testing "each join key is the id of the fact it names"
      (is (= :outbound/capacity (:obligation/subject (fact facts :obligation/id init))))
      (is (= init (:stamp/obligation (fact facts :stamp/id (str init "@" tt/current)))))
      (is (= [:outbound/message :outbound/start-send]
             (:obligation/transition (fact facts :obligation/id step))))
      (is (= #{:req/no-overload} (:law/satisfies (fact facts :law/id :outbound/capacity))))
      (is (= (set (keep :transition/id facts))
             (:law/targets (fact facts :law/id :outbound/capacity)))))))
