;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.betweenness
  "Brandes betweenness centrality via jgrapht.

   Score per node = fraction of shortest paths that pass through it.
   High betweenness = bridge node (refactor landmine / navigation hub).

   Uses jgrapht 1.5.3 BetweennessCentrality (Brandes O(V·E) for unweighted,
   O(V·E + V²·log V) for weighted with Dijkstra)."
  (:require [hive-dsl.result :as r]
            [hive-knowledge.graph-algos.adapters.csr :as csr]
            [hive-weave.parallel :as wp]
            [hive-knowledge.graph-algos.schema :as gs]
            [malli.core :as m])
  (:import))

(def ^:const default-samples 512)

(defn- pick-sources
  "k distinct dense ids drawn uniformly without replacement, reproducible
   from `seed`. k >= n returns every id in ascending order."
  ^ints [^long n ^long k ^long seed]
  (let [perm (int-array n)]
    (dotimes [i n] (aset perm i (int i)))
    (if (>= k n)
      perm
      (let [rnd (java.util.Random. seed)]
        (dotimes [i k]
          (let [j (+ i (.nextInt rnd (int (- n i))))
                t (aget perm i)]
            (aset perm i (aget perm j))
            (aset perm j t)))
        (java.util.Arrays/copyOf perm (int k))))))

(defn- brandes!
  "Unweighted Brandes accumulation from `sources` over directed CSR rows.
   Returns a double array of per-node dependency sums."
  ^doubles [^ints xadj ^ints adjncy ^ints sources]
  (let [n     (dec (alength xadj))
        m     (alength adjncy)
        score (double-array n)
        dist  (int-array n)
        sigma (double-array n)
        delta (double-array n)
        order (int-array n)
        head  (int-array n)
        pnext (int-array m)
        pval  (int-array m)]
    (java.util.Arrays/fill dist (int -1))
    (java.util.Arrays/fill head (int -1))
    (dotimes [si (alength sources)]
      (let [s (aget sources si)]
        (aset dist s (int 0))
        (aset sigma s 1.0)
        (aset order 0 s)
        (let [st (loop [qh 0 st (bit-shift-left 1 32)]
                   (let [qt (int (unsigned-bit-shift-right st 32))]
                     (if (>= qh qt)
                       st
                       (let [v  (aget order qh)
                             dv (aget dist v)
                             e  (aget xadj (unchecked-inc v))]
                         (recur
                          (unchecked-inc qh)
                          (long
                           (loop [p (aget xadj v) st st]
                             (if (>= p e)
                               st
                               (let [w  (aget adjncy p)
                                     qt (int (unsigned-bit-shift-right st 32))
                                     pc (int (bit-and st 0xFFFFFFFF))
                                     dw (aget dist w)]
                                 (cond
                                   (== dw -1)
                                   (do (aset dist w (unchecked-inc dv))
                                       (aset order qt w)
                                       (aset sigma w (aget sigma v))
                                       (aset pval pc v)
                                       (aset pnext pc (aget head w))
                                       (aset head w (int pc))
                                       (recur (unchecked-inc p)
                                              (bit-or (bit-shift-left (long (unchecked-inc qt)) 32)
                                                      (long (unchecked-inc pc)))))

                                   (== dw (unchecked-inc dv))
                                   (do (aset sigma w (+ (aget sigma w) (aget sigma v)))
                                       (aset pval pc v)
                                       (aset pnext pc (aget head w))
                                       (aset head w (int pc))
                                       (recur (unchecked-inc p)
                                              (bit-or (bit-shift-left (long qt) 32)
                                                      (long (unchecked-inc pc)))))

                                   :else
                                   (recur (unchecked-inc p) st)))))))))))
              cnt (int (unsigned-bit-shift-right st 32))]
          (loop [i (dec cnt)]
            (when (>= i 0)
              (let [w (aget order i)
                    c (/ (+ 1.0 (aget delta w)) (aget sigma w))]
                (loop [p (aget head w)]
                  (when (not= -1 p)
                    (let [v (aget pval p)]
                      (aset delta v (+ (aget delta v) (* (aget sigma v) c)))
                      (recur (aget pnext p)))))
                (when (not= w s)
                  (aset score w (+ (aget score w) (aget delta w)))))
              (recur (dec i))))
          (dotimes [i cnt]
            (let [v (aget order i)]
              (aset dist v (int -1))
              (aset sigma v 0.0)
              (aset delta v 0.0)
              (aset head v (int -1)))))))
    score))

(def ^:const default-parallelism 4)

(defn- chunk-sources
  "Split a dense source array into at most `parts` contiguous int arrays."
  [^ints sources parts]
  (let [k    (alength sources)
        p    (max 1 (min (long parts) (max 1 k)))
        size (quot (+ k (dec p)) p)]
    (vec (for [i (range 0 k size)]
           (java.util.Arrays/copyOfRange sources (int i) (int (min k (+ i size))))))))

(defn- run-brandes
  "Brandes over `sources`, split across `parallelism` workers when > 1.
   A worker that fails to report raises: a missing chunk would otherwise
   read as a smaller score rather than as a failure."
  [xadj adjncy sources parallelism chunk-timeout-ms]
  (let [p (long parallelism)]
    (if (<= p 1)
      (brandes! xadj adjncy sources)
      (let [chunks (chunk-sources sources p)
            parts  (wp/bounded-pmap {:concurrency p :timeout-ms (long chunk-timeout-ms)}
                                    (fn [c] (brandes! xadj adjncy c))
                                    chunks)]
        (when (or (not= (count parts) (count chunks)) (some nil? parts))
          (throw (ex-info "betweenness worker did not report"
                          {:chunks   (count chunks)
                           :reported (count (remove nil? parts))})))
        (let [^doubles acc (first parts)]
          (doseq [q (rest parts)]
            (let [^doubles q q]
              (dotimes [i (alength acc)]
                (aset acc i (+ (aget acc i) (aget q i))))))
          acc)))))

(defn compute
  "Brandes betweenness over the directed simple projection of the edge graph.
   Shortest paths are counted by HOP COUNT; the weight-fn decides only which
   arcs exist (weight > 0). Parallel arcs collapse, self-loops are dropped.

   Returns Result<{:scores {node-id score-double}
                   :nodes long :samples long :exact? bool}>.

   Scores are invariant under edge reversal, so there is no incoming-only
   variant: reversing every arc maps each path s->t to t->s and preserves
   the count through every vertex.

   opts:
     :normalize?       bool         — divide by (n-1)(n-2); default false
     :samples          long | :all  — source vertices to run from; default 512.
                                      Fewer than n gives a Brandes-Pich estimate
                                      scaled by n/k; :all is exact.
     :seed             long         — sampling seed; default 42
     :parallelism      long         — workers over disjoint source chunks;
                                      default 4. Results are independent of it.
     :chunk-timeout-ms long         — per-worker ceiling; default 300000"
  ([edges weight-fn]
   (compute edges weight-fn nil))
  ([edges weight-fn {:keys [normalize? samples seed parallelism chunk-timeout-ms]
                     :or   {normalize?       false
                            seed             42
                            parallelism      default-parallelism
                            chunk-timeout-ms 300000}}]
   (r/rescue (r/err :betweenness/compute-failed)
     (let [{:keys [out-xadj out-adj] :as g}
           (csr/build-directed edges weight-fn {:parallel :min :self-loops :drop})
           n       (long (:n g))
           k       (long (cond (nil? samples)   (min n default-samples)
                               (= :all samples) n
                               :else            (min n (long samples))))
           exact?  (>= k n)
           ^doubles raw (if (zero? n)
                          (double-array 0)
                          (run-brandes out-xadj out-adj
                                       (pick-sources n k (long seed))
                                       parallelism chunk-timeout-ms))
           scale   (if exact? 1.0 (/ (double n) (double k)))
           norm    (if (and normalize? (> n 2))
                     (/ 1.0 (* (double (dec n)) (double (- n 2))))
                     1.0)
           f       (* scale norm)]
       (when (not= 1.0 f)
         (dotimes [i n] (aset raw i (* f (aget raw i)))))
       (r/ok {:scores      (csr/scores->node-map g raw)
              :nodes       n
              :samples     k
              :exact?      exact?
              :parallelism parallelism
              :normalize?  normalize?})))))

(m/=> compute [:function
               [:=> [:cat gs/Arcs gs/WeightFn] gs/BetweennessResult]
               [:=> [:cat gs/Arcs gs/WeightFn gs/Opts] gs/BetweennessResult]])
