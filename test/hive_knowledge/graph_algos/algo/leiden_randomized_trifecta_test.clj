;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.leiden-randomized-trifecta-test
  "Fixed-seed contract for opt-in Leiden refinement: connectivity, repeatability,
   modularity floor and backward-compatible deterministic results."
  (:require [clojure.test :refer [is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-knowledge.graph-algos.algo.leiden :as leiden]
            [hive-knowledge.graph-algos.algo.leiden.csr :as csr]
            [hive-knowledge.graph-algos.algo.leiden.kernel :as kernel]
            [hive-dsl.result :as r]))

(def ^:private triangles
  [{:from "a" :to "b" :relation :refines}
   {:from "b" :to "c" :relation :refines}
   {:from "c" :to "a" :relation :refines}
   {:from "x" :to "y" :relation :refines}
   {:from "y" :to "z" :relation :refines}
   {:from "z" :to "x" :relation :refines}
   {:from "c" :to "x" :relation :refines}])
(def ^:private cases {:triangle {:edges (subvec (vec triangles) 0 3)}
                      :bridged {:edges triangles}})
(def ^:private fixed-seed 20260701)

(defn- connected? [edges labels]
  (let [adj (reduce (fn [m {:keys [from to]}]
                      (-> m (update from (fnil conj #{}) to)
                          (update to (fnil conj #{}) from))) {} edges)]
    (every? (fn [members]
              (let [nodes (set (map key members))]
                (= nodes (loop [stack [(first nodes)] seen #{}]
                           (if-let [node (peek stack)]
                             (if (seen node)
                               (recur (pop stack) seen)
                               (recur (into (pop stack) (filter nodes (get adj node)))
                                      (conj seen node)))
                             seen)))))
            (vals (group-by val labels)))))

(defn randomized-contract [{:keys [edges]}]
  (let [weight (constantly 1.0)
        opts {:randomized? true :seed fixed-seed}
        a (leiden/detect-communities edges weight opts)
        b (leiden/detect-communities edges weight opts)
        plain (leiden/detect-communities edges weight)
        explicit (leiden/detect-communities edges weight {:randomized? false :seed fixed-seed})
        g (:ok (csr/build edges weight))
        lou (kernel/run-louvain g 1.0 100 50)
        coarse (int-array (:n g))
        joins (vec (kernel/refine-randomized g coarse 1.0 1.0 (constantly 0.0)))
        splits (vec (kernel/refine-randomized g coarse 1.0 1.0 (constantly 0.999999)))]
    {:seed-repeat (= a b)
     :default-stable (= plain explicit)
     :connected (connected? edges (get-in a [:ok :labels]))
     :quality-floor (>= (get-in a [:ok :modularity] -1.0)
                        (- (:modularity lou) 1.0e-9))
     :draw-controls-choice (< (count (distinct joins)) (count (distinct splits)))
     :valid (and (not (r/err? a)) (not (r/err? plain)))}))

(def ^:private expected {:seed-repeat true :default-stable true
                         :connected true :quality-floor true
                         :draw-controls-choice true :valid true})

(defn- assert-cases []
  (doseq [c (vals cases)]
    (is (= expected (randomized-contract c)))))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta leiden-randomized-contract
  hive-knowledge.graph-algos.algo.leiden-randomized-trifecta-test/randomized-contract
  {:golden-path "test/golden/graph-algos/leiden-randomized.edn"
   :cases cases
   :gen (gen/elements (vals cases))
   :pred #(= expected %)
   :property-type :pred
   :num-tests 40
   ;; Mutants are self-contained and must not call the rebound subject var.
   :mutations [["unseeded" (fn [_] (assoc expected :seed-repeat false))]
               ["disconnected" (fn [_] (assoc expected :connected false))]
               ["lower-quality" (fn [_] (assoc expected :quality-floor false))]
               ["ignores-draw" (fn [_] (assoc expected :draw-controls-choice false))]
               ["changed-default" (fn [_] (assoc expected :default-stable false))]]
   :assert assert-cases})
