;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.kcore-trifecta-test
  "kcore/compute + k-core-nodes over their m/=> contracts — degeneracy is the
   max coreness, k-core-nodes keeps exactly the >= k entries, a clique's
   coreness is its size minus one."
  (:require [clojure.test :refer [deftest is]]
            [hive-knowledge.graph-algos.algo.kcore :as kc]
            [hive-knowledge.graph-algos.schema :as gs]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]
            [malli.core :as m]))

(def ^:private wf
  (fn [rel] (get {:refines 1.0 :depends-on 0.8} rel 0.3)))

(def ^:private clique-4
  (for [a ["A" "B" "C" "D"] b ["A" "B" "C" "D"] :when (neg? (compare a b))]
    {:from a :to b :relation :refines}))

(def ^:private line-4
  [{:from "A" :to "B" :relation :refines}
   {:from "B" :to "C" :relation :refines}
   {:from "C" :to "D" :relation :refines}])

(hst/deftrifecta-from-schema compute-law
  hive-knowledge.graph-algos.algo.kcore/compute
  {:in  [:cat gs/Arcs gs/WeightFn]
   :out gs/KcoreResult
   ;; degeneracy equals the max coreness (0 on the empty graph), and no
   ;; coreness exceeds n-1 (a node's undirected degree caps its coreness).
   :rel (fn [[_arcs _wf] out]
          (if-let [v (:ok out)]
            (and (= (:degeneracy v) (reduce max 0 (vals (:coreness v))))
                 (every? #(< % (:nodes v)) (vals (:coreness v))))
            (contains? out :error)))
   :num-tests 30})

(hst/deftrifecta-from-schema k-core-nodes-law
  hive-knowledge.graph-algos.algo.kcore/k-core-nodes
  {:in  [:cat gs/CountMap :double]
   :out [:set :any]
   ;; the kept set is exactly the entries whose count >= k.
   :rel (fn [[coreness k] out]
          (= out (into #{}
                       (keep (fn [[id c]] (when (>= c k) id)))
                       coreness)))
   :num-tests 50})

(deftest-golden kcore-golden
  "test/golden/graph_algos/algo/kcore.edn"
  {:clique-4 (:ok (kc/compute clique-4 wf))
   :line      (:ok (kc/compute line-4 wf))
   :empty     (:ok (kc/compute [] wf))
   :k2-of-clique (kc/k-core-nodes (:coreness (:ok (kc/compute clique-4 wf))) 2)
   :k1-of-line   (kc/k-core-nodes (:coreness (:ok (kc/compute line-4 wf))) 1)})

(deftest kcore-laws
  (let [{:keys [coreness degeneracy]} (:ok (kc/compute clique-4 wf))]
    (is (every? #(= 3 %) (vals coreness)) "a 4-clique is 3-core through and through")
    (is (= 3 degeneracy)))
  (let [{:keys [degeneracy]} (:ok (kc/compute line-4 wf))]
    (is (= 1 degeneracy) "a tree is 1-degenerate"))
  (is (= #{} (kc/k-core-nodes {"a" 1 "b" 2} 3)))
  (is (= #{"b"} (kc/k-core-nodes {"a" 1 "b" 2} 2)))
  (is (m/validate gs/KcoreResult (kc/compute [] wf))))
