;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.louvain-csr
  "Louvain over the flat-array edge snapshot (graph-algos.snapshot): the
   default community kernel. The map-based algo.louvain stays as the
   reference implementation; this one reproduces its answer.

   The reference is single-level (phase 1 only): no aggregation pass, no
   seed (it is deterministic), resolution gamma and max-iter as options. So
   is this kernel. Rule for rule:
   - every node starts in its own community, named by its dense id;
   - sweeps visit nodes in ascending dense id (= sorted node id) order and
     update labels and community totals asynchronously, inside the sweep;
   - candidates are the communities of a node's neighbours, other than its
     own; the self-loop is excluded from k_i,c but counted in k_i;
   - dQ(c) = (k_i,c - k_i,cur)/m - gamma * k_i * (tot_c - tot_cur + k_i)/(2m^2)
     with tot_cur INCLUDING node i, the reference's expression verbatim;
   - the best candidate is the largest dQ, ties to the smallest (str id) of
     the community; a node moves only when that dQ is positive;
   - stop after a sweep with no move or after max-iter sweeps.

   Primitive kernel: a stamp-marked per-community accumulator, so a node
   costs O(deg) and allocates nothing. No reflection, no boxed math."
  (:require [hive-dsl.result :as r]
            [hive-knowledge.graph-algos.schema :as gs]
            [hive-knowledge.graph-algos.snapshot :as snap]
            [malli.core :as m])
  (:import (java.util Arrays)))

(set! *warn-on-reflection* true)
(set! *unchecked-math* :warn-on-boxed)

(def ^:const default-resolution 1.0)
(def ^:const default-max-iter 30)

(defn local-move
  "Phase-1 Louvain over snapshot `s`. Answers fresh arrays; `s` is only read.
   opts: :resolution (default 1.0) :max-iter (default 30).

   The per-community accumulator kbuf is valid for community c only while
   mark[c] is set; every mark a node sets is cleared before the next node,
   so no value leaks across nodes or sweeps."
  ([s] (local-move s nil))
  ([{:keys [n m ^ints offsets ^ints targets ^doubles weights ^doubles degree ^ints tie-rank]}
    {:keys [resolution max-iter]}]
   (let [n       (long n)
         m       (double m)
         res     (double (or resolution default-resolution))
         max-it  (long (or max-iter default-max-iter))
         labels  (int-array n)
         tot     (Arrays/copyOf degree (int n))
         kbuf    (double-array n)
         mark    (boolean-array n)
         touched (int-array n)
         two-m2  (* 2.0 m m)]
     (dotimes [i n] (aset labels i (int i)))
     (loop [iter 0 moves 0]
       (let [swept
             (long
              (loop [v 0 mv 0]
                (if (>= v n)
                  mv
                  (let [cur (aget labels v)
                        ki  (aget degree v)
                        end (aget offsets (inc v))
                        nt  (long
                             (loop [p (aget offsets v) nt 0]
                               (if (< p end)
                                 (let [c (aget labels (aget targets p))
                                       w (aget weights p)]
                                   (if (aget mark c)
                                     (do (aset kbuf c (+ (aget kbuf c) w))
                                         (recur (inc p) nt))
                                     (do (aset mark c true)
                                         (aset kbuf c w)
                                         (aset touched nt c)
                                         (recur (inc p) (inc nt)))))
                                 nt)))
                        kcur   (if (aget mark cur) (aget kbuf cur) 0.0)
                        totcur (aget tot cur)
                        best   (long
                                (loop [j 0 bc -1 bd 0.0]
                                  (if (< j nt)
                                    (let [c (aget touched j)]
                                      (if (== c cur)
                                        (recur (inc j) bc bd)
                                        (let [d (- (/ (- (aget kbuf c) kcur) m)
                                                   (* res (/ (* ki (+ (- (aget tot c) totcur) ki))
                                                             two-m2)))]
                                          (if (or (neg? bc) (> d bd)
                                                  (and (== d bd)
                                                       (< (aget tie-rank c) (aget tie-rank bc))))
                                            (recur (inc j) (long c) d)
                                            (recur (inc j) bc bd)))))
                                    (if (and (>= bc 0) (pos? bd)) bc -1))))]
                    (dotimes [j nt] (aset mark (aget touched j) false))
                    (if (>= best 0)
                      (do (aset tot cur (- totcur ki))
                          (aset tot best (+ (aget tot best) ki))
                          (aset labels v (int best))
                          (recur (inc v) (inc mv)))
                      (recur (inc v) mv))))))
             moves (+ moves swept)]
         (if (or (zero? swept) (>= (inc iter) max-it))
           {:labels labels :iters (inc iter) :moves moves}
           (recur (inc iter) moves)))))))

(m/=> local-move [:function
                  [:=> [:cat gs/EdgeSnapshot] gs/LocalMoveResult]
                  [:=> [:cat gs/EdgeSnapshot gs/Opts] gs/LocalMoveResult]])

(defn modularity
  "Newman Q of dense `labels` over snapshot `s`, the formula of
   louvain/modularity: sum_c [in_c/2m - gamma (tot_c/2m)^2], in_c counting
   both arc directions and the self-loop diagonal."
  ([s labels] (modularity s labels default-resolution))
  ([{:keys [n m ^ints offsets ^ints targets ^doubles weights ^doubles degree ^doubles self-weight]}
    ^ints labels resolution]
   (let [n     (long n)
         two-m (* 2.0 (double m))
         res   (double resolution)]
     (if (or (zero? n) (zero? two-m))
       0.0
       (let [in  (double-array n)
             tot (double-array n)
             seen (boolean-array n)]
         (dotimes [v n]
           (let [c   (aget labels v)
                 end (aget offsets (inc v))]
             (aset seen c true)
             (aset tot c (+ (aget tot c) (aget degree v)))
             (aset in c (+ (aget in c) (aget self-weight v)))
             (loop [p (aget offsets v)]
               (when (< p end)
                 (when (== c (aget labels (aget targets p)))
                   (aset in c (+ (aget in c) (aget weights p))))
                 (recur (inc p))))))
         (loop [c 0 q 0.0]
           (if (< c n)
             (recur (inc c)
                    (if (aget seen c)
                      (+ q (- (/ (aget in c) two-m)
                              (* res (/ (* (aget tot c) (aget tot c)) (* two-m two-m)))))
                      q))
             q)))))))

(m/=> modularity [:function
                  [:=> [:cat gs/EdgeSnapshot gs/IntArray] :double]
                  [:=> [:cat gs/EdgeSnapshot gs/IntArray number?] :double]])

(defn community-count
  "Distinct community ids in dense `labels`."
  ^long [^ints labels]
  (let [n    (alength labels)
        seen (boolean-array n)]
    (loop [i 0 k 0]
      (if (< i n)
        (let [c (aget labels i)]
          (if (aget seen c)
            (recur (inc i) k)
            (do (aset seen c true) (recur (inc i) (inc k)))))
        k))))

(m/=> community-count [:=> [:cat gs/IntArray] nat-int?])

(defn detect-snapshot
  "Louvain over a built snapshot, answered in the reference's result shape."
  ([s] (detect-snapshot s nil))
  ([s opts]
   (if (or (zero? (long (:n s))) (zero? (double (:m s))))
     (r/ok {:labels {} :modularity 0.0 :communities 0 :iters 0})
     (let [{:keys [labels iters]} (local-move s opts)]
       (r/ok {:labels      (snap/labels->map s labels)
              :modularity  (modularity s labels (or (:resolution opts) default-resolution))
              :communities (community-count labels)
              :iters       iters})))))

(m/=> detect-snapshot [:function
                       [:=> [:cat gs/EdgeSnapshot] gs/LouvainResult]
                       [:=> [:cat gs/EdgeSnapshot gs/Opts] gs/LouvainResult]])

(defn detect-communities
  "Drop-in for algo.louvain/detect-communities: same arguments, same
   Result<{:labels :modularity :communities :iters}>."
  ([edges weight-fn] (detect-communities edges weight-fn nil))
  ([edges weight-fn opts]
   (detect-snapshot (snap/build edges weight-fn) opts)))

(m/=> detect-communities [:function
                          [:=> [:cat gs/Arcs gs/WeightFn] gs/LouvainResult]
                          [:=> [:cat gs/Arcs gs/WeightFn gs/Opts] gs/LouvainResult]])
