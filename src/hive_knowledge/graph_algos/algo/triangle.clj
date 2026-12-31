;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.triangle
  "Triangle counting + local clustering coefficient over a CSR projection.

   Triangle(v)  = number of unordered triangles incident at v.
   Coef(v)      = (2 · triangles(v)) / (deg(v) · (deg(v) - 1))
                  = ratio of closed-to-possible triplets centred at v.
   Coef(graph)  = average local coefficient (global density signal).

   Tight clusters in carto = god-module suspects.
   Tight clusters in KG    = epic-candidate flag."
  (:require [hive-dsl.result :as r]
            [hive-knowledge.graph-algos.adapters.csr :as csr]
            [hive-knowledge.graph-algos.schema :as gs]
            [malli.core :as m]))

(defn- triangles!
  "Forward intersection over ascending undirected CSR rows. Each triangle is
   visited once, at its lowest-id vertex. Returns [int-array-per-node total]."
  [^ints xadj ^ints adjncy]
  (let [n   (dec (alength xadj))
        tri (int-array n)
        total
        (loop [u 0 total 0]
          (if (>= u n)
            total
            (let [ue (aget xadj (unchecked-inc u))]
              (recur
               (unchecked-inc u)
               (long
                (loop [pu (aget xadj u) t total]
                  (if (>= pu ue)
                    t
                    (let [v (aget adjncy pu)]
                      (if (<= v u)
                        (recur (unchecked-inc pu) t)
                        (let [ve (aget xadj (unchecked-inc v))
                              b0 (loop [b (aget xadj v)]
                                   (if (and (< b ve) (<= (aget adjncy b) v))
                                     (recur (unchecked-inc b))
                                     b))]
                          (recur
                           (unchecked-inc pu)
                           (long
                            (loop [a (unchecked-inc pu) b b0 t t]
                              (if (or (>= a ue) (>= b ve))
                                t
                                (let [wa (aget adjncy a)
                                      wb (aget adjncy b)]
                                  (cond
                                    (== wa wb)
                                    (do (aset tri u (unchecked-inc (aget tri u)))
                                        (aset tri v (unchecked-inc (aget tri v)))
                                        (aset tri wa (unchecked-inc (aget tri wa)))
                                        (recur (unchecked-inc a) (unchecked-inc b) (unchecked-inc t)))

                                    (< wa wb)
                                    (recur (unchecked-inc a) b t)

                                    :else
                                    (recur a (unchecked-inc b) t)))))))))))))))))]
    [tri total]))

(defn compute
  "Triangle count per node + local clustering coefficient + graph-wide
   average + total triangle count, over the undirected simple projection
   of the edge graph.

   Returns Result<{:triangles       {node-id long}
                   :clustering-coef {node-id double}
                   :avg-coef        double
                   :global-triangles long}>."
  ([edges weight-fn]
   (compute edges weight-fn nil))
  ([edges weight-fn _opts]
   (r/rescue (r/err :triangle/compute-failed)
     (let [{:keys [xadj adjncy] :as g} (csr/build-undirected edges weight-fn)
           n            (long (:n g))
           [tri total]  (triangles! xadj adjncy)
           ^ints tri    tri
           ^ints xadj   xadj
           coef         (double-array n)]
       (dotimes [v n]
         (let [d (unchecked-subtract (aget xadj (unchecked-inc v)) (aget xadj v))]
           (aset coef v (double (if (< d 2)
                                  0.0
                                  (/ (* 2.0 (aget tri v))
                                     (* (double d) (double (dec d)))))))))
       (r/ok {:triangles        (csr/counts->node-map g tri)
              :clustering-coef  (csr/scores->node-map g coef)
              :avg-coef         (if (zero? n)
                                  0.0
                                  (/ (areduce coef i s 0.0 (+ s (aget coef i))) (double n)))
              :global-triangles (long total)
              :nodes            n})))))

(m/=> compute [:function
               [:=> [:cat gs/Arcs gs/WeightFn] gs/TriangleResult]
               [:=> [:cat gs/Arcs gs/WeightFn gs/Opts] gs/TriangleResult]])
