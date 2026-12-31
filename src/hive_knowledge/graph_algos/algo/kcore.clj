;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.kcore
  "k-core decomposition via jgrapht Coreness.

   Coreness(v) = largest k such that v belongs to the k-core
   (maximal subgraph where every vertex has degree ≥ k after iterative
   peeling). High coreness = structural backbone; low coreness = peripheral.

   Used for:
   - catchup filter: surface only k-core(axioms) instead of all 20 (GAV2-1.4)
   - carto detector :detect/low-kcore-orphan
   - cluster-quality scoring (peripheral nodes weaker fuse signal)"
  (:require [hive-dsl.result :as r]
            [hive-knowledge.graph-algos.adapters.csr :as csr]
            [hive-knowledge.graph-algos.schema :as gs]
            [malli.core :as m])
  (:import))

(defn- coreness!
  "Batagelj-Zaversnik bin-sort peeling over an undirected CSR. Returns an
   int array of coreness indexed by dense node id."
  ^ints [^ints xadj ^ints adjncy]
  (let [n   (dec (alength xadj))
        deg (int-array n)]
    (dotimes [v n]
      (aset deg v (unchecked-subtract (aget xadj (unchecked-inc v)) (aget xadj v))))
    (let [md   (areduce deg i m 0 (max m (aget deg i)))
          bin  (int-array (+ md 2))
          pos  (int-array n)
          vert (int-array n)]
      (dotimes [v n]
        (aset bin (aget deg v) (unchecked-inc (aget bin (aget deg v)))))
      (loop [d 0 start 0]
        (when (<= d md)
          (let [num (aget bin d)]
            (aset bin d (int start))
            (recur (inc d) (+ start num)))))
      (dotimes [v n]
        (let [d (aget deg v)
              p (aget bin d)]
          (aset pos v p)
          (aset vert p v)
          (aset bin d (unchecked-inc p))))
      (loop [d md]
        (when (pos? d)
          (aset bin d (aget bin (dec d)))
          (recur (dec d))))
      (aset bin 0 (int 0))
      (dotimes [i n]
        (let [v (aget vert i)
              e (aget xadj (unchecked-inc v))]
          (loop [p (aget xadj v)]
            (when (< p e)
              (let [u (aget adjncy p)]
                (when (> (aget deg u) (aget deg v))
                  (let [du (aget deg u)
                        pu (aget pos u)
                        pw (aget bin du)
                        w  (aget vert pw)]
                    (when (not= u w)
                      (aset pos u pw)
                      (aset vert pu w)
                      (aset pos w pu)
                      (aset vert pw u))
                    (aset bin du (unchecked-inc pw))
                    (aset deg u (unchecked-dec du)))))
              (recur (unchecked-inc p))))))
      deg)))

(defn compute
  "Compute coreness per node over the undirected simple projection of the
   edge graph.

   Returns Result<{:coreness {node-id k-long}
                   :degeneracy long  (max coreness in the graph)}>."
  ([edges weight-fn]
   (compute edges weight-fn nil))
  ([edges weight-fn _opts]
   (r/rescue (r/err :kcore/compute-failed)
     (let [{:keys [n xadj adjncy] :as g} (csr/build-undirected edges weight-fn)
           ^ints core (coreness! xadj adjncy)]
       (r/ok {:coreness   (csr/counts->node-map g core)
              :degeneracy (if (zero? (long n))
                            0
                            (areduce core i m 0 (max m (aget core i))))
              :nodes      n})))))

(m/=> compute [:function
               [:=> [:cat gs/Arcs gs/WeightFn] gs/KcoreResult]
               [:=> [:cat gs/Arcs gs/WeightFn gs/Opts] gs/KcoreResult]])

(defn k-core-nodes
  "Filter coreness map → only nodes with coreness ≥ k. Used by catchup
   filter to keep the structural backbone of an axiom/principle set."
  [coreness-map k]
  (into #{}
        (keep (fn [[id c]] (when (>= c k) id)))
        coreness-map))

(m/=> k-core-nodes [:=> [:cat gs/CountMap number?] [:set :any]])
