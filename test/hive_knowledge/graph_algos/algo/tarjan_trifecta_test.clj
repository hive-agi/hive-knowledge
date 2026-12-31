;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.tarjan-trifecta-test
  "tarjan SCC over its m/=> contract — components partition the node set,
   a directed cycle is one component, a DAG is all singletons, cycles-among
   keeps exactly the size >= 2 components."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest is]]
            [hive-knowledge.graph-algos.algo.tarjan :as tarjan]
            [hive-knowledge.graph-algos.schema :as gs]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]
            [malli.core :as m]))

(def ^:private cycle-3
  [{:from "A" :to "B" :relation :refines}
   {:from "B" :to "C" :relation :refines}
   {:from "C" :to "A" :relation :refines}])

(def ^:private dag-4
  [{:from "A" :to "B" :relation :refines}
   {:from "B" :to "C" :relation :refines}
   {:from "C" :to "D" :relation :refines}])

(def ^:private two-cycles
  ;; {A,B} cycle plus {C,D} cycle, B->C bridge.
  [{:from "A" :to "B" :relation :refines}
   {:from "B" :to "A" :relation :refines}
   {:from "B" :to "C" :relation :refines}
   {:from "C" :to "D" :relation :refines}
   {:from "D" :to "C" :relation :refines}])

(hst/deftrifecta-from-schema scc-law
  hive-knowledge.graph-algos.algo.tarjan/strongly-connected-components
  {:in  [:cat gs/Arcs]
   :out (gs/ok-of [:map [:components [:vector [:set :any]]]])
   ;; components are pairwise disjoint and their union is exactly the
   ;; endpoint set of the arc seq (self-loops included here — tarjan keeps
   ;; them as singleton components).
   :rel (fn [[arcs] out]
          (if-let [v (:ok out)]
            (let [comps (:components v)
                  union (reduce set/union #{} comps)
                  nodes (into #{} (comp (mapcat (juxt :from :to))
                                        (remove nil?))
                              arcs)]
              (and (= nodes union)
                   (= (count union) (reduce + 0 (map count comps)))))
            (contains? out :error)))
   :num-tests 30})

(deftest-golden tarjan-golden
  "test/golden/graph_algos/algo/tarjan.edn"
  (let [scc (fn [arcs] (mapv #(vec (sort %)) (:components (:ok (tarjan/strongly-connected-components arcs)))))
        cyc (fn [arcs] (mapv #(vec (sort %)) (:cycles (:ok (tarjan/cycles-among arcs)))))]
    {:adjacency  (tarjan/build-out-adjacency cycle-3)
     :cycle-3    (scc cycle-3)
     :dag-4      (scc dag-4)
     :two-cycles (scc two-cycles)
     :cycles-2   (cyc two-cycles)
     :cycles-dag (cyc dag-4)
     :empty      (scc [])}))

(deftest tarjan-laws
  (let [{:keys [components]} (:ok (tarjan/strongly-connected-components cycle-3))]
    (is (= 1 (count components)))
    (is (= #{"A" "B" "C"} (first components))))
  (let [{:keys [components]} (:ok (tarjan/strongly-connected-components dag-4))]
    (is (= 4 (count components)) "a DAG is all singletons"))
  (let [{:keys [cycles]} (:ok (tarjan/cycles-among two-cycles))]
    (is (= #{#{"A" "B"} #{"C" "D"}} (set cycles))))
  (is (= {:cycles [#{"A" "B" "C"}]} (:ok (tarjan/cycles-among cycle-3)))
      "a 3-cycle is one SCC of size 3, which IS a cycle")
  (is (m/validate (gs/ok-of [:map [:components [:vector [:set :any]]]])
                  (tarjan/strongly-connected-components []))))
