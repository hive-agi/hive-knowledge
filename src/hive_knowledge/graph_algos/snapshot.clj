;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.snapshot
  "Flat-array edge snapshot: the read-only graph value the primitive graph
   kernels run over (decision 2026-12-06, an earlier bug report).

   Built from the same arc seq every sync algorithm takes ({:from :to
   :relation :confidence} maps plus a relation weight-fn). Pure
   construction: the arrays are allocated here and never written after
   `build` returns; no kernel may mutate them.

     :n           long             node count
     :ids         ^objects (n)     dense id -> node id
     :index       java.util.Map    node id -> Integer dense id (read-only)
     :offsets     ^ints (n+1)      row v = [offsets[v], offsets[v+1])
     :targets     ^ints            neighbour dense ids, both directions
     :weights     ^doubles         index-aligned arc weights
     :self-weight ^doubles (n)     the adjacency diagonal: 2 x self-loop weight
     :degree      ^doubles (n)     weighted degree (self-loops count twice)
     :tie-rank    ^ints (n)        rank of (str id) among all ids
     :m           double           total undirected edge weight (sum of w)

   The arc rules are those of hive-knowledge.graph-algos.algo.louvain's
   build-graph, so the kernels can reproduce it exactly:
   - weight = (weight-fn (norm-relation relation)) * confidence; a nil or
     false weight is 0.0 and a nil confidence is 1.0. An arc whose weight is
     not positive (zero, negative) is DROPPED, so neither of its endpoints
     enters the snapshot through it.
   - a self-loop is KEPT: it adds 2w to the endpoint's :self-weight and
     :degree and w to :m, and no row entry.
   - parallel (duplicate) arcs stay separate row entries; every kernel only
     sums them, which is what the reference's merged adjacency holds.
   - endpoints are opaque values, nil included (the reference keeps a nil
     endpoint as a node). Ids are compared by java equals/hashCode.

   Dense ids follow `compare` order of the node ids, the reference's sweep
   order. :tie-rank orders ids by their `str`, the reference's tie-break.
   Weights are doubles, not floats: a float weight moves modularity by
   ~1e-8 against the reference, measured on 300 random graphs."
  (:require [hive-knowledge.graph-algos.schema :as gs]
            [malli.core :as m])
  (:import (java.util ArrayList Arrays Comparator HashMap)))

(set! *warn-on-reflection* true)
(set! *unchecked-math* :warn-on-boxed)

(def ^:private ^:const init-cap 256)

(defn- norm-relation
  [rel]
  (cond (keyword? rel) rel
        (string? rel)  (keyword rel)
        :else          (keyword (str rel))))

(defn- arc-weight
  ^double [weight-fn e]
  (let [w (weight-fn (norm-relation (:relation e)))
        c (:confidence e)]
    (* (double (or w 0.0)) (double (if (some? c) c 1.0)))))

(defn- grow-ints
  ^ints [^ints a ^long need]
  (if (<= need (alength a)) a (Arrays/copyOf a (int (max need (* 2 (alength a)))))))

(defn- grow-doubles
  ^doubles [^doubles a ^long need]
  (if (<= need (alength a)) a (Arrays/copyOf a (int (max need (* 2 (alength a)))))))

(defn- intern-id!
  "Dense first-seen id of `node`, assigning the next one on a miss. Mutates
   only the builder-local index and names."
  ^long [^HashMap index ^ArrayList names node]
  (let [hit (.get index node)]
    (if (nil? hit)
      (let [i (.size names)]
        (.put index node (Integer/valueOf i))
        (.add names node)
        i)
      (long (.intValue ^Integer hit)))))

(defn- collect-arcs
  "One pass over `edges`: the kept arcs as parallel primitive arrays over
   first-seen dense ids, valid on [0, :e)."
  [edges weight-fn]
  (let [index (HashMap.)
        names (ArrayList.)]
    (loop [es (seq edges)
           k  0
           fs (int-array init-cap)
           ts (int-array init-cap)
           ws (double-array init-cap)]
      (if es
        (let [e (first es)
              w (arc-weight weight-fn e)]
          (if (pos? w)
            (let [fi (intern-id! index names (:from e))
                  ti (intern-id! index names (:to e))
                  ^ints fs (grow-ints fs (inc k))
                  ^ints ts (grow-ints ts (inc k))
                  ^doubles ws (grow-doubles ws (inc k))]
              (aset fs k (int fi))
              (aset ts k (int ti))
              (aset ws k w)
              (recur (next es) (inc k) fs ts ws))
            (recur (next es) k fs ts ws)))
        {:index index :names names :e k :from fs :to ts :w ws}))))

(defn- sort-ids!
  "Sort the ids by `compare`, rewrite `index` to the sorted dense ids and
   remap the first-seen ids in `from`/`to` on [0,e). Answers the sorted ids."
  ^objects [^HashMap index ^ArrayList names ^ints from ^ints to e]
  (let [e    (long e)
        n    (.size names)
        ids  (.toArray names)
        ^Comparator cmp compare
        rank (int-array n)]
    (Arrays/sort ids cmp)
    (dotimes [i n] (.put index (aget ids i) (Integer/valueOf (int i))))
    (dotimes [i n] (aset rank i (.intValue ^Integer (.get index (.get names i)))))
    (dotimes [k e]
      (aset from k (aget rank (aget from k)))
      (aset to k (aget rank (aget to k))))
    ids))

(defn- tie-ranks
  "int[n]: position of each id in `str` order. Identity when every id is a
   String, whose `compare` order already is its `str` order."
  ^ints [^objects ids]
  (let [n    (alength ids)
        rank (int-array n)]
    (if (every? string? ids)
      (dotimes [i n] (aset rank i (int i)))
      (let [strs  (object-array n)
            order (object-array n)
            cmp   (reify Comparator
                    (compare [_ a b]
                      (.compareTo ^String (aget strs (.intValue ^Integer a))
                                  ^String (aget strs (.intValue ^Integer b)))))]
        (dotimes [i n]
          (aset strs i (str (aget ids i)))
          (aset order i (Integer/valueOf (int i))))
        (Arrays/sort order cmp)
        (dotimes [r n] (aset rank (.intValue ^Integer (aget order r)) (int r)))))
    rank))

(defn build
  "Edge-arc seq + relation weight-fn -> an EdgeSnapshot (see ns docstring)."
  [edges weight-fn]
  (let [{:keys [index names e from to w]} (collect-arcs edges weight-fn)
        e       (long e)
        ^ints from from
        ^ints to to
        ^doubles w w
        ids     (sort-ids! index names from to e)
        n       (alength ids)
        offs    (int-array (inc n))
        selfw   (double-array n)
        degree  (double-array n)
        m       (loop [k 0 m 0.0]
                  (if (< k e)
                    (let [s (aget from k) t (aget to k) wk (aget w k)]
                      (aset degree s (+ (aget degree s) wk))
                      (aset degree t (+ (aget degree t) wk))
                      (if (== s t)
                        (aset selfw s (+ (aget selfw s) (* 2.0 wk)))
                        (do (aset offs (inc s) (inc (aget offs (inc s))))
                            (aset offs (inc t) (inc (aget offs (inc t))))))
                      (recur (inc k) (+ m wk)))
                    m))]
    (dotimes [v n] (aset offs (inc v) (+ (aget offs (inc v)) (aget offs v))))
    (let [arcs    (aget offs n)
          targets (int-array arcs)
          weights (double-array arcs)
          fill    (Arrays/copyOf offs (int n))]
      (dotimes [k e]
        (let [s (aget from k) t (aget to k) wk (aget w k)]
          (when-not (== s t)
            (let [ps (aget fill s) pt (aget fill t)]
              (aset targets ps t) (aset weights ps wk) (aset fill s (inc ps))
              (aset targets pt s) (aset weights pt wk) (aset fill t (inc pt))))))
      {:n           n
       :ids         ids
       :index       index
       :offsets     offs
       :targets     targets
       :weights     weights
       :self-weight selfw
       :degree      degree
       :tie-rank    (tie-ranks ids)
       :m           m})))

(m/=> build [:=> [:cat gs/Arcs gs/WeightFn] gs/EdgeSnapshot])

(defn node-id
  "Node id of dense id `i`."
  [{:keys [^objects ids]} i]
  (aget ids (int i)))

(m/=> node-id [:=> [:cat gs/EdgeSnapshot nat-int?] gs/NodeId])

(defn dense-id
  "Dense id of `node`, or nil when it is not in the snapshot."
  [{:keys [^java.util.Map index]} node]
  (when-let [i (.get index node)] (long (.intValue ^Integer i))))

(m/=> dense-id [:=> [:cat gs/EdgeSnapshot gs/NodeId] [:maybe nat-int?]])

(defn labels->map
  "Dense community per dense node -> {node-id community-node-id}: a dense
   community id names the node it was seeded from, the reference's label."
  [{:keys [n ^objects ids]} ^ints labels]
  (let [n (long n)]
    (persistent!
     (loop [i 0 acc (transient {})]
       (if (< i n)
         (recur (inc i) (assoc! acc (aget ids i) (aget ids (aget labels i))))
         acc)))))

(m/=> labels->map [:=> [:cat gs/EdgeSnapshot gs/IntArray] gs/LabelMap])

(defn arc-bytes
  "Primitive-array bytes held by a snapshot (the id objects excluded)."
  [{:keys [n ^ints targets]}]
  (let [n (long n) a (long (alength targets))]
    (+ (* 4 (inc n)) (* 12 a) (* 20 n))))

(m/=> arc-bytes [:=> [:cat gs/EdgeSnapshot] nat-int?])
