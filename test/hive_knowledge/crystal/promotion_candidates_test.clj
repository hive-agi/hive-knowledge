(ns hive-knowledge.crystal.promotion-candidates-test
  "Promotion reads the edge rows the host KG answers, keyed :kg-edge/<k>.

   Measured on the live KG, 2026-12-06: all 332 :co-accessed edges of one
   scope carried :kg-edge/confidence (0.3 to 0.8) and read as nil through the
   bare :confidence key, so no edge ever reached the promotion threshold."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.crystal.hooks :as hooks]))

(def ^:private candidates #'hooks/promotion-candidates)
(def ^:private promotable? #'hooks/co-access-edge-promotable?)

(def ^:private host-rows
  "Rows shaped like hive-mcp's get-edges-by-relation answer."
  [{:kg-edge/id "e1" :kg-edge/from "a" :kg-edge/to "b"
    :kg-edge/relation :co-accessed :kg-edge/confidence 0.3}
   {:kg-edge/id "e2" :kg-edge/from "b" :kg-edge/to "c"
    :kg-edge/relation :co-accessed :kg-edge/confidence 0.8}
   {:kg-edge/id "e3" :kg-edge/from "c" :kg-edge/to "d"
    :kg-edge/relation :co-accessed}])

(deftest host-rows-keep-their-confidence-and-endpoints
  (is (= [{:from "b" :to "c" :confidence 0.8}
          {:from "a" :to "b" :confidence 0.3}
          {:from "c" :to "d" :confidence 0.0}]
         (candidates host-rows 10))))

(deftest only-rows-at-or-above-the-threshold-are-promotable
  (is (= [true false false]
         (mapv #(promotable? % hooks/default-promotion-threshold)
               (candidates host-rows 10)))))

(deftest limit-keeps-the-strongest
  (is (= [{:from "b" :to "c" :confidence 0.8}]
         (candidates host-rows 1))))

(deftest bare-arc-maps-read-the-same
  (testing "a row without the host namespace is read by its bare keys"
    (is (= [{:from "x" :to "y" :confidence 0.9}]
           (candidates [{:from "x" :to "y" :confidence 0.9}] 5))))
  (testing "the host key wins when a row carries both"
    (is (= [{:from "h" :to "y" :confidence 0.2}]
           (candidates [{:from "x" :kg-edge/from "h" :to "y"
                         :confidence 0.9 :kg-edge/confidence 0.2}]
                       5)))))

(deftest no-edges-no-candidates
  (is (= [] (candidates nil 5)))
  (is (= [] (candidates [] 5))))
