;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.leiden-zachary-trifecta-test
  "Fixed-seed quality benchmark on Zachary's karate club (34 nodes / 78 edges):
   the opt-in seeded stochastic refinement must not lose modularity against the
   deterministic Leiden path. Both Q values are recorded in the golden.
   Deterministic Leiden lands on Q 0.4188 (4 communities); the refined run at
   theta 0.5 and the fixed seed lifts it strictly to 0.4198, the known optimum."
  (:require [clojure.test :refer [is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-knowledge.graph-algos.algo.leiden :as leiden]))

(def ^:private zachary-adjacency
  "Zachary (1977) karate club, 1-indexed; each entry is node -> higher-numbered
   neighbours, so every undirected edge appears exactly once (78 in total)."
  {1  [2 3 4 5 6 7 8 9 11 12 13 14 18 20 22 32]
   2  [3 4 8 14 18 20 22 31]
   3  [4 8 9 10 14 28 29 33]
   4  [8 13 14]
   5  [7 11]
   6  [7 11 17]
   7  [17]
   9  [31 33 34]
   10 [34]
   14 [34]
   15 [33 34]
   16 [33 34]
   19 [33 34]
   20 [34]
   21 [33 34]
   23 [33 34]
   24 [26 28 30 33 34]
   25 [26 28 32]
   26 [32]
   27 [30 34]
   28 [34]
   29 [32 34]
   30 [33 34]
   31 [33 34]
   32 [33 34]
   33 [34]})

(def ^:private zachary-edges
  (vec (for [[from tos] (sort zachary-adjacency)
             to tos]
         {:from (str "n" from) :to (str "n" to) :relation :refines})))

(def ^:private fixed-seed 20260701)

(def ^:private refine-theta
  "Sampling temperature for the refined run. At the default 0.01 the sampler
   is almost greedy and ties the deterministic path. With the local-move
   self-loop fix, deterministic Leiden reaches Q 0.4188 here, and 0.5 explores
   enough that this seed lifts it to 0.4198, the known optimum for this graph."
  0.5)

(defn- round6 [x] (/ (Math/round (* 1.0e6 (double x))) 1.0e6))

(defn zachary-quality [{:keys [edges seed]}]
  (let [weight (constantly 1.0)
        det    (:ok (leiden/detect-communities edges weight))
        refined (:ok (leiden/detect-communities
                      edges weight {:randomized? true :seed seed :theta refine-theta}))
        q-det  (:modularity det)
        q-ref  (:modularity refined)]
    {:nodes (count (:labels det))
     :edges (count edges)
     :q-deterministic (round6 q-det)
     :q-refined (round6 q-ref)
     :communities-deterministic (:communities det)
     :communities-refined (:communities refined)
     :refined-at-least-deterministic (>= q-ref (- q-det 1.0e-9))
     :refined-strictly-better (> q-ref (+ q-det 1.0e-6))}))

(def ^:private cases {:zachary {:edges zachary-edges :seed fixed-seed}})

(defn- sane? [{:keys [nodes edges refined-at-least-deterministic]}]
  (and (= 34 nodes) (= 78 edges) (true? refined-at-least-deterministic)))

(defn- lifted? [{:keys [q-deterministic q-refined refined-strictly-better]}]
  (and (true? refined-strictly-better)
       (> q-deterministic 0.41)
       (> q-refined 0.4195)))

(defn- assert-cases []
  (is (= 78 (count zachary-edges)))
  (doseq [c (vals cases)]
    (let [out (zachary-quality c)]
      (is (sane? out))
      (is (lifted? out) "refinement lifts Q strictly above the deterministic path")
      (is (= out (zachary-quality c)) "fixed seed is repeatable"))))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta leiden-zachary-quality
  hive-knowledge.graph-algos.algo.leiden-zachary-trifecta-test/zachary-quality
  {:golden-path "test/golden/graph-algos/leiden-zachary.edn"
   :cases cases
   :gen (gen/elements (vals cases))
   :pred sane?
   :property-type :pred
   :num-tests 5
   ;; Mutants are self-contained and must not call the rebound subject var.
   :mutations [["lower-quality" (fn [_] {:nodes 34 :edges 78 :refined-at-least-deterministic false})]
               ["lost-node" (fn [_] {:nodes 33 :edges 78 :refined-at-least-deterministic true})]
               ["lost-edge" (fn [_] {:nodes 34 :edges 77 :refined-at-least-deterministic true})]]
   :assert assert-cases})
