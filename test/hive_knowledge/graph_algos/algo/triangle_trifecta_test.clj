;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.triangle-trifecta-test
  "triangle/compute over its m/=> contract — a closed triangle counts once
   globally with coef 1.0 at every vertex; a line has none; per-node counts
   sum to three times the global count."
  (:require [clojure.test :refer [deftest is]]
            [hive-knowledge.graph-algos.algo.triangle :as tri]
            [hive-knowledge.graph-algos.schema :as gs]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]
            [malli.core :as m]))

(def ^:private wf
  (fn [rel] (get {:refines 1.0 :depends-on 0.8} rel 0.3)))

(def ^:private closed-3
  [{:from "A" :to "B" :relation :refines}
   {:from "B" :to "C" :relation :refines}
   {:from "A" :to "C" :relation :refines}])

(def ^:private line-4
  [{:from "A" :to "B" :relation :refines}
   {:from "B" :to "C" :relation :refines}
   {:from "C" :to "D" :relation :refines}])

(def ^:private diamond
  ;; A-B-C triangle plus C-D pendant: D has degree 1, coef 0.
  (conj closed-3 {:from "C" :to "D" :relation :depends-on}))

(hst/deftrifecta-from-schema compute-law
  hive-knowledge.graph-algos.algo.triangle/compute
  {:in  [:cat gs/Arcs gs/WeightFn]
   :out gs/TriangleResult
   ;; per-node triangle counts sum to 3x the global count (each triangle is
   ;; counted at its three vertices) and every coefficient lies in [0,1].
   :rel (fn [[_arcs _wf] out]
          (if-let [v (:ok out)]
            (and (= (* 3 (:global-triangles v))
                    (reduce + 0 (vals (:triangles v))))
                 (every? #(<= 0.0 % 1.0) (vals (:clustering-coef v))))
            (contains? out :error)))
   :num-tests 30})

(deftest-golden triangle-golden
  "test/golden/graph_algos/algo/triangle.edn"
  {:closed-3 (:ok (tri/compute closed-3 wf))
   :diamond  (:ok (tri/compute diamond wf))
   :line     (:ok (tri/compute line-4 wf))
   :empty    (:ok (tri/compute [] wf))})

(deftest triangle-laws
  (let [{:keys [triangles clustering-coef avg-coef global-triangles]}
        (:ok (tri/compute closed-3 wf))]
    (is (= 1 global-triangles))
    (is (every? #(= 1 %) (vals triangles)))
    (is (every? #(= 1.0 %) (vals clustering-coef)))
    (is (= 1.0 avg-coef)))
  (let [{:keys [global-triangles clustering-coef]} (:ok (tri/compute diamond wf))]
    (is (= 1 global-triangles))
    (is (= 0.0 (get clustering-coef "D")) "a pendant vertex closes nothing"))
  (let [{:keys [global-triangles avg-coef]} (:ok (tri/compute line-4 wf))]
    (is (= 0 global-triangles))
    (is (= 0.0 avg-coef)))
  (is (m/validate gs/TriangleResult (tri/compute [] wf))))
