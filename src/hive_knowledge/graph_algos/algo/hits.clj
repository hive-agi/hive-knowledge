;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.hits
  "HITS hubs & authorities (Kleinberg 1998) — pure Clojure power iteration.

   jgrapht 1.5.3 does NOT ship HITS (it has Katz, Alpha, PageRank, but no
   HITS), so this is a hand-rolled iterative impl.

   Algorithm:
     - hub(v)  = Σ auth(w) for w ∈ out-neighbors(v)
     - auth(v) = Σ hub(w)  for w ∈ in-neighbors(v)
     - Initialise both vectors to 1, normalise to unit L2 each iteration
     - Converge when ||h_{k+1} - h_k||_∞ < tol AND same for auth

   On the hive KG: axioms with many inbound :refines/:implements edges
   become high-authority. Memories that cite many axioms (navigation
   memories per axiom 20260506224904) become high-hub."
  (:require [hive-knowledge.graph-algos.adapters.csr :as csr]
            [hive-dsl.result :as r]
            [hive-knowledge.graph-algos.schema :as gs]
            [malli.core :as m]))

(def ^:const default-max-iter 100)
(def ^:const default-tol      1e-8)

(def ^:private csr-opts
  "HITS reads the raw arc multiset: a parallel arc is a second vote and a
   self-loop is a real one."
  {:parallel :keep :self-loops :keep})

(defn- gather!
  "dst[v] <- sum of src over row v of (xadj, adj). Returns dst.
   Row count is (dec (alength xadj)); it is not a separate parameter because
   Clojure caps a primitive-taking fn at four args."
  ^doubles [^doubles dst ^doubles src ^ints xadj ^ints adj]
  (dotimes [v (dec (alength xadj))]
    (let [end (aget xadj (unchecked-inc v))]
      (aset dst v
            (double
             (loop [p (aget xadj v) acc 0.0]
               (if (< p end)
                 (recur (unchecked-inc p) (+ acc (aget src (aget adj p))))
                 acc))))))
  dst)

(defn- normalise!
  "Scale `a` to unit L2 in place, unless the norm is zero or NaN. Returns a."
  ^doubles [^doubles a ^long n]
  (let [norm (Math/sqrt (loop [i 0 acc 0.0]
                          (if (< i n)
                            (recur (unchecked-inc i)
                                   (+ acc (* (aget a i) (aget a i))))
                            acc)))]
    (when-not (or (zero? norm) (Double/isNaN norm))
      (dotimes [i n] (aset a i (/ (aget a i) norm))))
    a))

(defn- linf
  ^double [^doubles a ^doubles b ^long n]
  (loop [i 0 acc 0.0]
    (if (< i n)
      (recur (unchecked-inc i) (Math/max acc (Math/abs (- (aget a i) (aget b i)))))
      acc)))

(defn- scores->map
  [nodes ^doubles a]
  (persistent!
   (reduce-kv (fn [m i node] (assoc! m node (aget a i)))
              (transient {})
              nodes)))

(defn compute
  "Run HITS power iteration. Returns Result<{:hub {n → score}
                                              :auth {n → score}
                                              :iters int
                                              :converged? bool}>."
  ([edges weight-fn]
   (compute edges weight-fn nil))
  ([edges weight-fn {:keys [max-iter tol]
                     :or   {max-iter default-max-iter
                            tol      default-tol}}]
   (let [{:keys [out-xadj out-adj in-xadj in-adj] nodes :idx->node}
         (csr/build-directed edges weight-fn csr-opts)
         n (count nodes)]
     (if (zero? n)
       (r/ok {:hub {} :auth {} :iters 0 :converged? true})
       (let [tol      (double tol)
             max-iter (long max-iter)
             hub      (double-array n 1.0)
             auth     (double-array n 1.0)
             hub'     (double-array n)
             auth'    (double-array n)]
         (loop [hub ^doubles hub auth ^doubles auth
                hub' ^doubles hub' auth' ^doubles auth'
                iter 0]
           (normalise! (gather! auth' hub in-xadj in-adj) n)
           (normalise! (gather! hub' auth' out-xadj out-adj) n)
           (let [hub-delta  (linf hub hub' n)
                 auth-delta (linf auth auth' n)
                 iters      (unchecked-inc iter)
                 done       (fn [converged?]
                              (r/ok {:hub        (scores->map nodes hub')
                                     :auth       (scores->map nodes auth')
                                     :iters      iters
                                     :converged? converged?}))]
             (cond
               (and (< hub-delta tol) (< auth-delta tol)) (done true)
               (>= iters max-iter)                        (done false)
               ;; swap: this iteration's output becomes the next one's input,
               ;; and the buffers just read become the next scratch pair.
               :else (recur hub' auth' hub auth iters)))))))))

(m/=> compute [:function
               [:=> [:cat gs/Arcs gs/WeightFn] gs/HitsResult]
               [:=> [:cat gs/Arcs gs/WeightFn gs/Opts] gs/HitsResult]])
