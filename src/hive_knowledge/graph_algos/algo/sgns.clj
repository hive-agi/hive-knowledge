;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.sgns
  "Skipgram with negative sampling (SGNS), trained by plain seeded SGD on
   primitive double arrays. No deep-diamond: its AOT jar was dropped from
   :deps on 2026-10-08 (see deps.edn).

   Pipeline stage after skipgram-pairs/sample-pairs:

     corpus --sample-pairs--> {:positive [[f c] ..] :negative [[f c] ..]}
            --train--> {node double[dim]}

   Unlike node2vec's PPMI + dense SVD (capped at 5000 nodes) memory is
   O(n * dim) and training is O(epochs * pairs * dim), so it scales past the
   dense guard. Pure: the same pairs, options and seed give the same vectors."
  (:require [hive-knowledge.graph-algos.algo.skipgram-pairs :as pairs]
            [malli.core :as m]))

(def ^:const default-epochs 5)
(def ^:const default-lr 0.025)

(defn- validate!
  [dim epochs lr]
  (when-not (and (integer? dim) (pos? dim)
                 (integer? epochs) (<= 0 epochs)
                 (number? lr) (pos? (double lr)))
    (throw (ex-info "dim must be positive, epochs nonnegative and lr positive"
                    {:dim dim :epochs epochs :lr lr}))))

(defn- vocabulary
  "Stable node order (sorted by printed form, as skipgram-pairs does)."
  [positive negative]
  (vec (sort-by pr-str (set (mapcat identity (concat positive negative))))))

(defn- examples
  "Parallel primitive arrays: focus index, context index, label (1 or 0)."
  [idx positive negative]
  (let [rows (concat (map #(conj % 1) positive) (map #(conj % 0) negative))
        n (count rows)
        fs (int-array n) cs (int-array n) ls (int-array n)]
    (doseq [[i [f c l]] (map-indexed vector rows)]
      (aset fs i (int (idx f)))
      (aset cs i (int (idx c)))
      (aset ls i (int l)))
    [fs cs ls]))

(defn- init-input
  "Input vectors uniform in [-0.5, 0.5) / dim, drawn in index order."
  ^doubles [^java.util.Random rng n dim]
  (let [w (double-array (* (long n) (long dim)))]
    (dotimes [i (alength w)]
      (aset w i (/ (- (.nextDouble rng) 0.5) (double dim))))
    w))

(defn- shuffle-order!
  "Fisher-Yates over a fresh index array, driven by `rng`."
  ^ints [^java.util.Random rng n]
  (let [order (int-array (range n))]
    (loop [i (dec (long n))]
      (when (pos? i)
        (let [j (.nextInt rng (inc i))
              t (aget order i)]
          (aset order i (aget order j))
          (aset order j t)
          (recur (dec i)))))
    order))

(defn- sgd-step!
  "One logistic update of focus row f against context row c toward `label`."
  [^doubles w ^doubles c ^doubles tmp f ctx label dim lr]
  (let [dim (long dim)
        fo (* (long f) dim)
        co (* (long ctx) dim)
        dot (loop [k 0 acc 0.0]
              (if (< k dim)
                (recur (inc k) (+ acc (* (aget w (+ fo k)) (aget c (+ co k)))))
                acc))
        score (/ 1.0 (+ 1.0 (Math/exp (- dot))))
        g (* (double lr) (- (double label) score))]
    (dotimes [k dim]
      (aset tmp k (aget w (+ fo k))))
    (dotimes [k dim]
      (aset w (+ fo k) (+ (aget w (+ fo k)) (* g (aget c (+ co k))))))
    (dotimes [k dim]
      (aset c (+ co k) (+ (aget c (+ co k)) (* g (aget tmp k)))))))

(defn train
  "Train SGNS embeddings from skipgram-pairs output.

   opts: :dim (required, pos-int), :epochs (default 5), :lr (default 0.025,
   decayed linearly to 1e-4 x lr over the run), :seed (default 0).
   Each epoch visits every positive (label 1) and negative (label 0) pair
   once, in a seeded shuffled order. Returns {node double[dim]} of input
   vectors; {} when there are no pairs."
  [{:keys [positive negative]} {:keys [dim epochs lr seed]
                                :or {epochs default-epochs lr default-lr seed 0}}]
  (validate! dim epochs lr)
  (let [vocab (vocabulary positive negative)
        n (count vocab)]
    (if (zero? n)
      {}
      (let [idx (zipmap vocab (range))
            [^ints fs ^ints cs ^ints ls] (examples idx positive negative)
            m (alength fs)
            rng (java.util.Random. (long seed))
            w (init-input rng n dim)
            c (double-array (* n (long dim)))
            tmp (double-array dim)
            total (max 1 (* (long epochs) m))
            lr0 (double lr)]
        (dotimes [e epochs]
          (let [^ints order (shuffle-order! rng m)]
            (dotimes [s m]
              (let [i (aget order s)
                    progress (/ (double (+ (* e m) s)) total)
                    lr-t (* lr0 (max 1.0e-4 (- 1.0 progress)))]
                (sgd-step! w c tmp (aget fs i) (aget cs i) (aget ls i) dim lr-t)))))
        (into {} (map (fn [node i]
                        [node (java.util.Arrays/copyOfRange w (int (* (long i) (long dim)))
                                                            (int (* (inc (long i)) (long dim))))])
                      vocab (range)))))))

(def ^:private Pairs
  [:map
   [:positive [:sequential [:vector {:min 2 :max 2} :any]]]
   [:negative [:sequential [:vector {:min 2 :max 2} :any]]]])

(def ^:private TrainOpts
  [:map [:dim :int] [:epochs {:optional true} :int]
   [:lr {:optional true} number?] [:seed {:optional true} :int]])

(def ^:private Embeddings
  [:map-of :any [:fn #(instance? (Class/forName "[D") %)]])

(m/=> train [:=> [:cat Pairs TrainOpts] Embeddings])

(defn embed-corpus
  "Sample pairs from a walk corpus and train on them with one seed.
   opts: :window (default 5), :negatives k (default 5), plus train's opts."
  [corpus {:keys [window negatives seed] :or {window 5 negatives 5 seed 0} :as opts}]
  (train (pairs/sample-pairs corpus window negatives seed) (assoc opts :seed seed)))

(m/=> embed-corpus [:=> [:cat [:sequential [:sequential :any]] TrainOpts] Embeddings])
