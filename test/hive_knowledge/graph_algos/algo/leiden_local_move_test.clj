;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.leiden-local-move-test
  "local-move! on aggregated graphs. Aggregation stores a super-node's internal
   mass as a self-loop. That self-loop belongs to the node itself, not to its
   community, so it must not count as attachment to the community the node
   currently sits in. Counting it biases every super-node toward staying put,
   which froze Leiden at level 1 (Zachary Q 0.3614 instead of ~0.42)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.graph-algos.algo.leiden :as leiden]
            [hive-knowledge.graph-algos.algo.leiden.kernel :as kernel]))

(defn- two-super-nodes
  "Two super-nodes, each with a self-loop of weight `self`, joined by a
   cross edge of weight `cross` (stored in both directions)."
  [self cross]
  (let [deg (+ self cross)]
    {:n        2
     :xadj     (int-array [0 2 4])
     :adjncy   (int-array [0 1 0 1])
     :eweights (double-array [self cross cross self])
     :degree   (double-array [deg deg])
     :two-m    (* 2.0 deg)}))

(defn- local-move-from-singletons [g]
  (let [comm (int-array (range (:n g)))
        tot  (kernel/init-comm-tot g comm)]
    (kernel/local-move! g comm tot 1.0 100)
    (vec comm)))

(deftest self-loop-does-not-anchor-a-super-node
  (testing "merging raises Q (separate -0.1667, merged 0.0), so both land together"
    (let [g (two-super-nodes 3.0 6.0)
          labels (local-move-from-singletons g)]
      (is (apply = labels))
      (is (> (kernel/compute-modularity g (int-array labels) 1.0)
             (kernel/compute-modularity g (int-array [0 1]) 1.0)))))
  (testing "a dominant self-loop still keeps the nodes apart"
    (is (= [0 1] (local-move-from-singletons (two-super-nodes 20.0 1.0))))))

(def ^:private zachary-edges
  (vec (for [[from tos] {1  [2 3 4 5 6 7 8 9 11 12 13 14 18 20 22 32]
                         2  [3 4 8 14 18 20 22 31]
                         3  [4 8 9 10 14 28 29 33]
                         4  [8 13 14]
                         5  [7 11]   6  [7 11 17]  7  [17]
                         9  [31 33 34] 10 [34] 14 [34] 15 [33 34] 16 [33 34]
                         19 [33 34] 20 [34] 21 [33 34] 23 [33 34]
                         24 [26 28 30 33 34] 25 [26 28 32] 26 [32] 27 [30 34]
                         28 [34] 29 [32 34] 30 [33 34] 31 [33 34] 32 [33 34]
                         33 [34]}
             to tos]
         {:from (str "n" from) :to (str "n" to) :relation :refines})))

(deftest zachary-reaches-the-four-community-optimum
  (testing "deterministic Leiden aggregates past level 1 (Q ~0.4188, best known 0.4198)"
    (let [{:keys [modularity communities]}
          (:ok (leiden/detect-communities zachary-edges (constantly 1.0)))]
      (is (= 78 (count zachary-edges)))
      (is (> modularity 0.41))
      (is (= 4 communities)))))
