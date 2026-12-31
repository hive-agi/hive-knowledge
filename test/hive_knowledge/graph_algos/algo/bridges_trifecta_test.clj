;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.bridges-trifecta-test
  "bridges/detect over its m/=> contract — bridges of a generated graph are
   edges whose removal raises the component count; a pure line graph is all
   bridges with every internal node a cut vertex."
  (:require [clojure.test :refer [deftest is]]
            [hive-knowledge.graph-algos.algo.bridges :as bridges]
            [hive-knowledge.graph-algos.schema :as gs]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]
            [malli.core :as m]))

(def ^:private wf
  (fn [rel] (get {:refines 1.0 :depends-on 0.8} rel 0.3)))

(def ^:private line-4
  [{:from "A" :to "B" :relation :refines}
   {:from "B" :to "C" :relation :refines}
   {:from "C" :to "D" :relation :refines}])

(def ^:private triangle
  [{:from "A" :to "B" :relation :refines}
   {:from "B" :to "C" :relation :refines}
   {:from "A" :to "C" :relation :refines}])

(hst/deftrifecta-from-schema detect-law
  hive-knowledge.graph-algos.algo.bridges/detect
  {:in  [:cat gs/Arcs gs/WeightFn]
   :out gs/BridgesResult
   ;; on ok: components >= 1, bridge weights are positive (weight-fn passes
   ;; them), and a bridge never repeats an unordered endpoint pair.
   ;; components = 0 exactly when no kept arc (self-loops and cut edges are
   ;; dropped by the projection, as in the csr adapter), >= 1 otherwise
   :rel (fn [[arcs wf] out]
          (if-let [v (:ok out)]
            (let [pairs (map (fn [{:keys [from to]}] #{from to}) (:bridges v))
                  kept? (some (fn [{:keys [from to relation]}]
                                (and from to (not= from to)
                                     (pos? (double (wf relation)))))
                              arcs)]
              (and (if kept?
                     (pos? (:components v))
                     (zero? (:components v)))
                   (every? #(pos? (:weight %)) (:bridges v))
                   (= (count pairs) (count (distinct pairs)))))
            (contains? out :error)))
   :num-tests 30})

(deftest-golden bridges-golden
  "test/golden/graph_algos/algo/bridges.edn"
  {:line     (:ok (bridges/detect line-4 wf))
   :triangle (:ok (bridges/detect triangle wf))
   :empty    (:ok (bridges/detect [] wf))})

(deftest bridges-laws-on-lines
  (let [{:keys [bridges cut-vertices components]} (:ok (bridges/detect line-4 wf))]
    (is (= 3 (count bridges)) "every line edge is a bridge")
    (is (= #{"B" "C"} (set cut-vertices)) "internal nodes are cut vertices")
    (is (= 1 components)))
  (let [{:keys [bridges cut-vertices]} (:ok (bridges/detect triangle wf))]
    (is (empty? bridges) "a cycle has no bridges")
    (is (empty? cut-vertices)))
  (is (m/validate gs/BridgesResult (bridges/detect [] wf))))
