;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.adapters.csr
  "Compressed Sparse Row projections of a weighted edge seq.

   One projection, read by every primitive-array kernel (leiden, kcore,
   triangle, betweenness, hits). Dense integer node ids in [0,n) index
   every array.

   Arc weight = (weight-fn relation) * confidence. An arc is DROPPED when
   either endpoint is nil or the weight is non-positive.

   Undirected shape — `build-undirected`:
     :n         long
     :idx->node (vector node-id)      dense id -> original node id
     :node->idx {node-id long}
     :xadj      ^ints (n+1)           row offsets; row v = [xadj[v], xadj[v+1])
     :adjncy    ^ints                 neighbour dense ids, each row ASCENDING
     :eweights  ^doubles              index-aligned weights
     :degree    ^doubles (n)          weighted degree
     :two-m     double                sum of :degree
   Each arc is inserted in both directions, parallel arcs are SUMMED and
   self-loops are dropped.

   Directed shape — `build-directed`:
     :n :idx->node :node->idx
     :out-xadj ^ints (n+1) :out-adj ^ints :out-w ^doubles   row v = arcs leaving v
     :in-xadj  ^ints (n+1) :in-adj  ^ints :in-w  ^doubles   row v = arcs entering v
   opts:
     :parallel   :keep (default) | :sum | :min — how parallel arcs collapse
     :self-loops :drop (default) | :keep
   :keep leaves each row in edge-input order; :sum and :min sort each row
   ASCENDING by neighbour id."
  (:require [malli.core :as m]
            [hive-knowledge.graph-algos.schema :as gs]))

(def ^:private ^:const init-cap 256)

(defn- norm-relation
  [rel]
  (cond (keyword? rel) rel
        (string? rel)  (keyword rel)
        :else          (keyword (str rel))))

(defn- grow-ints
  ^ints [^ints a ^long need]
  (if (<= need (alength a))
    a
    (java.util.Arrays/copyOf a (int (max need (* 2 (long (alength a))))))))

(defn- grow-doubles
  ^doubles [^doubles a ^long need]
  (if (<= need (alength a))
    a
    (java.util.Arrays/copyOf a (int (max need (* 2 (long (alength a))))))))

(defn- collect-arcs
  "edges -> {:n :idx->node :node->idx :m :from ^ints :to ^ints :aw ^doubles}.
   :from/:to/:aw are valid over indices [0,:m); they may be longer."
  [edges weight-fn keep-self-loops?]
  (let [idx   (java.util.HashMap.)
        names (java.util.ArrayList.)
        id!   (fn ^long [node]
                (let [hit (.get idx node)]
                  (if hit
                    (long ^Integer hit)
                    (let [i (.size names)]
                      (.put idx node (int i))
                      (.add names node)
                      (long i)))))]
    (loop [es (seq edges)
           m  0
           fs (int-array init-cap)
           ts (int-array init-cap)
           ws (double-array init-cap)]
      (if (nil? es)
        (let [nodes (vec names)]
          {:n         (count nodes)
           :idx->node nodes
           :node->idx (persistent!
                       (reduce-kv (fn [acc i node] (assoc! acc node i))
                                  (transient {}) nodes))
           :m         m
           :from      fs
           :to        ts
           :aw        ws})
        (let [e    (first es)
              from (:from e)
              to   (:to e)
              w    (* (double (or (weight-fn (norm-relation (:relation e))) 0.0))
                      (double (or (:confidence e) 1.0)))]
          (if (and (some? from) (some? to) (pos? w)
                   (or keep-self-loops? (not= from to)))
            (let [^ints    fs' (grow-ints fs (inc m))
                  ^ints    ts' (grow-ints ts (inc m))
                  ^doubles ws' (grow-doubles ws (inc m))]
              (aset fs' m (int (id! from)))
              (aset ts' m (int (id! to)))
              (aset ws' m w)
              (recur (next es) (inc m) fs' ts' ws'))
            (recur (next es) m fs ts ws)))))))

(defn- csr-rows
  "Arc k contributes dst[k] to row src[k] with weight w[k], for k in [0,m).
   merge-op :keep leaves rows in arc order; :sum / :min sort each row
   ascending by neighbour and collapse duplicates with that operation.
   Returns [^ints xadj ^ints adj ^doubles wts]."
  [n m ^ints src ^ints dst ^doubles w merge-op]
  (let [n    (long n)
        m    (long m)
        xadj (int-array (inc n))]
    (dotimes [k m]
      (let [v (unchecked-inc (aget src k))]
        (aset xadj v (unchecked-inc (aget xadj v)))))
    (dotimes [v n]
      (aset xadj (unchecked-inc v)
            (unchecked-add (aget xadj (unchecked-inc v)) (aget xadj v))))
    (let [fill (int-array n)
          adj0 (int-array m)
          w0   (double-array m)]
      (dotimes [k m]
        (let [v (aget src k)
              p (unchecked-add (aget xadj v) (aget fill v))]
          (aset adj0 p (aget dst k))
          (aset w0 p (aget w k))
          (aset fill v (unchecked-inc (aget fill v)))))
      (if (= :keep merge-op)
        [xadj adj0 w0]
        (let [sum?  (= :sum merge-op)
              adj1  (int-array m)
              w1    (double-array m)
              xadj1 (int-array (inc n))]
          (loop [v 0, off 0]
            (if (>= v n)
              (do (aset xadj1 (int n) (int off))
                  [xadj1
                   (java.util.Arrays/copyOf adj1 (int off))
                   (java.util.Arrays/copyOf w1 (int off))])
              (let [s   (aget xadj v)
                    e   (aget xadj (unchecked-inc v))
                    len (unchecked-subtract e s)
                    buf (long-array len)]
                (dotimes [k len]
                  (aset buf k (bit-or (bit-shift-left (long (aget adj0 (unchecked-add s k))) 32)
                                      (long k))))
                (java.util.Arrays/sort buf)
                (aset xadj1 v (int off))
                (recur
                 (unchecked-inc v)
                 (long
                  (loop [k 0, o off, cur -1, acc 0.0]
                    (if (>= k len)
                      (if (neg? cur)
                        o
                        (do (aset adj1 o (int cur)) (aset w1 o acc) (unchecked-inc o)))
                      (let [enc (aget buf k)
                            nb  (int (unsigned-bit-shift-right enc 32))
                            pos (int (bit-and enc 0xFFFFFFFF))
                            wv  (aget w0 (unchecked-add s pos))]
                        (cond
                          (neg? cur)  (recur (unchecked-inc k) o nb wv)
                          (== nb cur) (recur (unchecked-inc k) o cur
                                             (if sum? (+ acc wv) (Math/min acc wv)))
                          :else       (do (aset adj1 o (int cur))
                                          (aset w1 o acc)
                                          (recur (unchecked-inc k) (unchecked-inc o) nb wv))))))))))))))))

(defn- sort-nodes
  "Reassign dense ids so :idx->node is ascending, remapping :from and :to."
  [{:keys [n idx->node m from to] :as collected}]
  (let [sorted (vec (sort idx->node))
        n->i   (persistent!
                (reduce-kv (fn [acc i node] (assoc! acc node i)) (transient {}) sorted))
        rank   (int-array n)
        ^ints from from
        ^ints to   to]
    (dotimes [i n] (aset rank i (int (n->i (nth idx->node i)))))
    (dotimes [k m]
      (aset from k (aget rank (aget from k)))
      (aset to   k (aget rank (aget to k))))
    (assoc collected :idx->node sorted :node->idx n->i)))

(defn build-undirected
  "Symmetric CSR over `edges`; see ns docstring for the shape.

   opts:
     :node-order :first-seen (default) | :sorted — dense id assignment.
       :sorted makes the projection independent of edge-seq order, which
       every tie-break in a downstream kernel then inherits."
  ([edges weight-fn] (build-undirected edges weight-fn nil))
  ([edges weight-fn {:keys [node-order] :or {node-order :first-seen}}]
   (let [{:keys [n idx->node node->idx m from to aw]}
         (cond-> (collect-arcs edges weight-fn false)
           (= :sorted node-order) sort-nodes)
        n     (long n)
        m     (long m)
        two-m (* 2 m)
        ^ints from      from
        ^ints to        to
        ^doubles aw     aw
        src   (int-array two-m)
        dst   (int-array two-m)
        ws    (double-array two-m)]
    (dotimes [k m]
      (aset src k (aget from k))
      (aset dst k (aget to k))
      (aset ws  k (aget aw k))
      (aset src (unchecked-add m k) (aget to k))
      (aset dst (unchecked-add m k) (aget from k))
      (aset ws  (unchecked-add m k) (aget aw k)))
    (let [[^ints xadj ^ints adjncy ^doubles eweights] (csr-rows n two-m src dst ws :sum)
          degree (double-array n)]
      (dotimes [v n]
        (let [e (aget xadj (unchecked-inc v))]
          (aset degree v
                (double
                 (loop [p (aget xadj v) acc 0.0]
                   (if (< p e)
                     (recur (unchecked-inc p) (+ acc (aget eweights p)))
                     acc))))))
      {:n         n
       :idx->node idx->node
       :node->idx node->idx
       :xadj      xadj
       :adjncy    adjncy
       :eweights  eweights
       :degree    degree
       :two-m     (areduce degree i acc 0.0 (+ acc (aget degree i)))}))))

(m/=> build-undirected [:function
                        [:=> [:cat gs/Arcs gs/WeightFn] gs/CsrUndirected]
                        [:=> [:cat gs/Arcs gs/WeightFn gs/Opts] gs/CsrUndirected]])

(defn build-directed
  "Two-direction CSR over `edges`; see ns docstring for the shape and opts."
  ([edges weight-fn] (build-directed edges weight-fn nil))
  ([edges weight-fn {:keys [parallel self-loops] :or {parallel :keep self-loops :drop}}]
   (let [{:keys [n idx->node node->idx m from to aw]}
         (collect-arcs edges weight-fn (= :keep self-loops))
         n (long n)
         m (long m)
         [out-xadj out-adj out-w] (csr-rows n m from to aw parallel)
         [in-xadj in-adj in-w]    (csr-rows n m to from aw parallel)]
     {:n         n
      :idx->node idx->node
      :node->idx node->idx
      :out-xadj  out-xadj
      :out-adj   out-adj
      :out-w     out-w
      :in-xadj   in-xadj
      :in-adj    in-adj
      :in-w      in-w})))

(m/=> build-directed [:function
                      [:=> [:cat gs/Arcs gs/WeightFn] gs/CsrDirected]
                      [:=> [:cat gs/Arcs gs/WeightFn gs/Opts] gs/CsrDirected]])

(defn labels->node-map
  "Dense int label array -> {node-id label} via :idx->node.
   `label-fn` maps a dense community id to the downstream label value
   (default: the dense int id)."
  ([csr labels] (labels->node-map csr labels identity))
  ([{:keys [n idx->node]} ^ints labels label-fn]
   (persistent!
    (loop [i 0 acc (transient {})]
      (if (>= i (long n))
        acc
        (recur (inc i)
               (assoc! acc (nth idx->node i) (label-fn (aget labels i)))))))))


(m/=> labels->node-map [:function
                         [:=> [:cat gs/CsrBase gs/IntArray] gs/LabelMap]
                         [:=> [:cat gs/CsrBase gs/IntArray gs/WeightFn] gs/LabelMap]])

(defn scores->node-map
  "Dense double score array -> {node-id score} via :idx->node."
  [{:keys [n idx->node]} ^doubles scores]
  (persistent!
   (loop [i 0 acc (transient {})]
     (if (>= i (long n))
       acc
       (recur (inc i) (assoc! acc (nth idx->node i) (aget scores i)))))))

(m/=> scores->node-map [:=> [:cat gs/CsrBase gs/DoubleArray] gs/ScoreMap])



(defn counts->node-map
  "Dense int/long count array -> {node-id long} via :idx->node."
  [{:keys [n idx->node]} ^ints counts]
  (persistent!
   (loop [i 0 acc (transient {})]
     (if (>= i (long n))
       acc
       (recur (inc i) (assoc! acc (nth idx->node i) (long (aget counts i))))))))

(m/=> counts->node-map [:=> [:cat gs/CsrBase gs/IntArray] gs/CountMap])
