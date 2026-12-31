;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.betweenness-trifecta-test
  "betweenness/compute over its m/=> contract — exact run (:samples :all):
   line graphs score internal nodes, reversal invariance holds, star centers
   dominate."
  (:require [clojure.test :refer [deftest is]]
            [hive-knowledge.graph-algos.algo.betweenness :as bet]
            [hive-knowledge.graph-algos.schema :as gs]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]
            [malli.core :as m]))

(def ^:private wf
  (fn [rel] (get {:refines 1.0 :depends-on 0.8} rel 0.3)))

(def ^:private exact {:samples :all})

(def ^:private line-4
  [{:from "A" :to "B" :relation :refines}
   {:from "B" :to "C" :relation :refines}
   {:from "C" :to "D" :relation :refines}])

;; directed CSR projection: shortest paths are counted by hop count on the
;; DIRECTED arcs, so a leaf->hub->leaf path needs arcs both ways.
(def ^:private star
  (into [{:from "hub" :to "a" :relation :refines}
         {:from "hub" :to "b" :relation :refines}
         {:from "hub" :to "c" :relation :refines}
         {:from "hub" :to "d" :relation :refines}]
        (map (fn [leaf] {:from leaf :to "hub" :relation :depends-on}))
        ["a" "b" "c" "d"]))

(defn- same-scores?
  "True when A and B score the same nodes alike up to rounding. Reversing the
   arcs changes the order in which the path fractions are added, so the last
   bits of a sum may differ."
  [a b]
  (and (= (set (keys a)) (set (keys b)))
       (every? (fn [[k x]] (< (abs (- (double x) (double (get b k)))) 1e-9)) a)))

(hst/deftrifecta-from-schema compute-law
  hive-knowledge.graph-algos.algo.betweenness/compute
  {:in  [:cat gs/Arcs gs/WeightFn gs/Opts]
   :out gs/BetweennessResult
   ;; scores key exactly the kept nodes, every score is non-negative, and the
   ;; node set is invariant under arc reversal (documented invariant).
   :rel (fn [[arcs wf _opts] out]
          (if-let [v (:ok out)]
            (let [rev   (mapv (fn [a] (assoc a :from (:to a) :to (:from a))) arcs)
                  out2  (bet/compute rev wf {:samples :all})
                  nodes (into #{}
                            (comp (filter (fn [{:keys [from to relation]}]
                                            (and from to (not= from to)
                                                 (pos? (double (wf relation))))))
                                  (mapcat (juxt :from :to)))
                            arcs)]
              (and (= nodes (set (keys (:scores v))))
                   (every? #(<= 0.0 %) (vals (:scores v)))
                   (same-scores? (:scores v) (get-in out2 [:ok :scores]))))
            (contains? out :error)))
   :num-tests 20})

(deftest-golden betweenness-golden
  "test/golden/graph_algos/algo/betweenness.edn"
  {:line (:ok (bet/compute line-4 wf exact))
   :star (:ok (bet/compute star wf exact))
   :empty (:ok (bet/compute [] wf exact))})

(deftest betweenness-laws
  (let [{:keys [scores exact?]} (:ok (bet/compute line-4 wf exact))]
    (is exact?)
    (is (every? pos? (vals (select-keys scores ["B" "C"])))
        "internal line nodes carry paths")
    (is (zero? (get scores "A")))
    (is (zero? (get scores "D"))
        "endpoints carry none"))
  (let [{:keys [scores]} (:ok (bet/compute star wf exact))]
    (is (> (get scores "hub")
           (reduce max 0.0 (vals (dissoc scores "hub"))))
        "the star center dominates its leaves"))
  (is (m/validate gs/BetweennessResult (bet/compute [] wf exact))))
