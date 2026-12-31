;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.label-propagation-trifecta-test
  "label-propagation/detect-communities over its m/=> contract — labels
   partition the kept nodes into :communities many groups; two disjoint
   cliques never share a label."
  (:require [clojure.test :refer [deftest is]]
            [hive-knowledge.graph-algos.algo.label-propagation :as lp]
            [hive-knowledge.graph-algos.schema :as gs]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]
            [malli.core :as m]))

(def ^:private wf
  (fn [rel] (get {:refines 1.0 :depends-on 0.8} rel 0.3)))

(defn- clique [prefix ids]
  (vec (for [a ids b ids :when (neg? (compare (str a) (str b)))]
         {:from (str prefix a) :to (str prefix b) :relation :refines})))

(def ^:private two-cliques
  (into (clique "L" ["a" "b" "c" "d"])
        (clique "R" ["a" "b" "c" "d"])))

(hst/deftrifecta-from-schema detect-communities-law
  hive-knowledge.graph-algos.algo.label-propagation/detect-communities
  {:in  [:cat gs/Arcs gs/WeightFn]
   :out gs/LabelPropResult
   ;; labels partition the kept node set into exactly :communities groups.
   :rel (fn [[arcs wf] out]
          (if-let [v (:ok out)]
            (let [nodes (into #{}
                              (comp (filter (fn [{:keys [from to relation]}]
                                              (and from to (not= from to)
                                                   (pos? (double (wf relation))))))
                                    (mapcat (juxt :from :to)))
                              arcs)]
              (and (= nodes (set (keys (:labels v))))
                   (= (:communities v) (count (distinct (vals (:labels v)))))))
            (contains? out :error)))
   :num-tests 20})

(deftest-golden label-propagation-golden
  "test/golden/graph_algos/algo/label_propagation.edn"
  (let [v (:ok (lp/detect-communities two-cliques wf {:seed 7}))]
    ;; label INDICES are seed-dependent; pin the partition, not the ints.
    {:communities (:communities v)
     :iters       (:iters v)
     :algo        (:algo v)
     :partition   (vec (sort (map (fn [grp] (vec (sort (map key grp))))
                                  (vals (group-by val (:labels v))))))}))

(deftest label-propagation-laws
  (let [v (:ok (lp/detect-communities two-cliques wf {:seed 7}))]
    (is (= 2 (:communities v)))
    (is (not= (get-in v [:labels "La"]) (get-in v [:labels "Ra"]))
        "disjoint cliques never share a label"))
  (let [v (:ok (lp/detect-communities [] wf))]
    (is (= 0 (:communities v)))
    (is (= {} (:labels v))))
  (is (m/validate gs/LabelPropResult (lp/detect-communities two-cliques wf))))
