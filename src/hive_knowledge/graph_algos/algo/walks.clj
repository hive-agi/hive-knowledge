;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.walks
  "Random-walk corpus generation for graph embedding (Node2Vec/DeepWalk).

   v2: full Node2Vec second-order biased walks (p, q per Grover/Leskovec
   2016). Each step samples a neighbor with probability proportional to
   edge weight times the search bias alpha(prev, next): 1/p to return to
   prev, 1 for neighbors of prev, 1/q otherwise. p = q = 1 (or absent)
   degrades exactly to v1 DeepWalk uniform walks (Perozzi et al 2014) —
   bit-identical corpus for the same seed.

   Output corpus shape: `[[node1 node2 node3 ...] ...]` — a vec of walks,
   each walk a vec of node ids. Consumers (Node2Vec PPMI builder, skipgram
   trainer) iterate the corpus to count co-occurrences."
  (:require [hive-dsl.result :as r]
            [hive-knowledge.graph-algos.schema :as gs]
            [malli.core :as m]))

(def ^:const default-walks-per-node 10)
(def ^:const default-walk-length    40)
(def ^:const default-p              1.0)
(def ^:const default-q              1.0)

(defn- norm-relation
  [rel]
  (cond (keyword? rel) rel
        (string? rel)  (keyword rel)
        :else          (keyword (str rel))))

(defn- build-weighted-adjacency
  "Undirected weighted adjacency: {node [[neighbor weight] ...]}.
   Used by sampling step. Edges where weight × confidence ≤ 0 are dropped."
  [edges weight-fn]
  (reduce
   (fn [adj {:keys [from to relation confidence] :or {confidence 1.0}}]
     (let [w (* (or (weight-fn (norm-relation relation)) 0.0) confidence)]
       (if (and from to (pos? w))
         (-> adj
             (update from (fnil conj []) [to w])
             (update to   (fnil conj []) [from w]))
         adj)))
   {}
   edges))

(defn- neighbor-sets
  "Parallel index {node #{neighbor ...}} over a weighted adjacency, giving
   O(1) membership checks for prev-adjacency during biased sampling."
  [adj]
  (persistent!
   (reduce-kv (fn [m node nbrs]
                (assoc! m node (into #{} (map first) nbrs)))
              (transient {})
              adj)))

(defn- weighted-sample
  "Pick one [neighbor weight] from neighbors weighted by w. `rng` is a
   java.util.Random; uses 1 nextDouble per call."
  [^java.util.Random rng neighbors]
  (let [total (reduce + 0.0 (map second neighbors))]
    (if (zero? total)
      nil
      (let [target (* total (.nextDouble rng))]
        (loop [acc 0.0 [[n w] & rest] neighbors]
          (let [acc' (+ acc w)]
            (cond
              (>= acc' target) n
              (seq rest)       (recur acc' rest)
              :else            n)))))))

(defn- bias-neighbors
  "Rescale [neighbor weight] candidates by the Node2Vec search bias
   alpha(prev, x) (Grover/Leskovec 2016): w/p when x = prev (return move),
   w when x is adjacent to prev, w/q otherwise. Preserves the adjacency
   scan order so the cumulative-scan sampler visits neighbors exactly as
   the uniform path does."
  [neighbors prev prev-nbrs p q]
  (let [p (double p)
        q (double q)]
    (mapv (fn [[x w]]
            (cond
              (= x prev)              [x (/ (double w) p)]
              (contains? prev-nbrs x) [x w]
              :else                   [x (/ (double w) q)]))
          neighbors)))

(defn single-walk
  "Generate one walk of length `len` starting from `start`. Returns
   [start, ...]; shorter than `len` only if a sink (no out-edges) is hit.

   Second-order (Node2Vec) when p or q differ from 1.0: candidate weights
   are rescaled by alpha(prev, x) before the cumulative-scan sample. The
   first step of every walk has no prev and is plain weighted sampling.
   When p = q = 1.0 candidates reach the sampler untouched, so the RNG
   stream and corpus are bit-identical to v1 uniform DeepWalk. Exactly one
   rng .nextDouble per step in every mode."
  [^java.util.Random rng adj nbr-sets start len p q]
  (let [uniform? (and (== 1.0 (double p)) (== 1.0 (double q)))]
    (loop [path  (transient [start])
           here  start
           prev  nil
           k     1]
      (if (>= k len)
        (persistent! path)
        (let [neighbors (get adj here)]
          (if (empty? neighbors)
            (persistent! path)
            (let [cands (if (or uniform? (nil? prev))
                          neighbors
                          (bias-neighbors neighbors prev (get nbr-sets prev) p q))
                  nxt   (weighted-sample rng cands)]
              (if (nil? nxt)
                (persistent! path)
                (recur (conj! path nxt) nxt here (inc k))))))))))

(m/=> single-walk [:=> [:cat [:fn {:error/message "should be a java.util.Random"} #(instance? java.util.Random %)]
                        [:map-of :any [:sequential :any]]
                        [:map-of :any [:set :any]]
                        :any pos-int? number? number?]
                   [:vector :any]])

(defn generate-corpus
  "Generate a random-walk corpus (uniform DeepWalk or p/q-biased Node2Vec).

   opts:
     :walks-per-node  long    default 10
     :walk-length     long    default 40
     :seed            long    default 42 (deterministic with seed)
     :p               number  default 1.0 — Node2Vec return parameter
     :q               number  default 1.0 — Node2Vec in-out parameter

   :p/:q must be positive numbers, else (r/err :walks/invalid-bias).
   p = q = 1.0 (or absent) reproduces the v1 uniform corpus bit-identically
   for the same seed (same RNG draw count, scan order, node iteration).

   Returns Result<{:corpus [[node ...] ...]
                   :nodes #{...}
                   :walks-per-node :walk-length :seed :p :q}>."
  ([edges weight-fn] (generate-corpus edges weight-fn nil))
  ([edges weight-fn {:keys [walks-per-node walk-length seed p q]
                     :or   {walks-per-node default-walks-per-node
                            walk-length     default-walk-length
                            seed            42
                            p               default-p
                            q               default-q}}]
   (if-not (and (number? p) (pos? p) (number? q) (pos? q))
     (r/err :walks/invalid-bias {:p p :q q})
     (r/rescue (r/err :walks/generate-failed)
       (let [adj      (build-weighted-adjacency edges weight-fn)
             nbr-sets (neighbor-sets adj)
             ;; Hash-order node iteration kept deliberately (NOT sorted):
             ;; sorting would shift the RNG stream and break bit-compat of
             ;; p=q=1 corpora with v1 for the same seed.
             nodes    (keys adj)
             rng      (java.util.Random. (long seed))
             corpus
             (persistent!
              (reduce
               (fn [acc start]
                 (reduce (fn [a _]
                           (conj! a (single-walk rng adj nbr-sets start
                                                 walk-length p q)))
                         acc
                         (range walks-per-node)))
               (transient [])
               nodes))]
         (r/ok {:corpus          corpus
                :nodes           (set nodes)
                :walks-per-node  walks-per-node
                :walk-length     walk-length
                :seed            seed
                :p               p
                :q               q
                :total-walks     (count corpus)}))))))

(m/=> generate-corpus [:function
                       [:=> [:cat gs/Arcs gs/WeightFn] gs/CorpusResult]
                       [:=> [:cat gs/Arcs gs/WeightFn gs/Opts] gs/CorpusResult]])