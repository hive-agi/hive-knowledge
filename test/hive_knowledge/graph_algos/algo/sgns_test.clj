;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.sgns-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-knowledge.graph-algos.algo.node2vec :as n2v]
            [hive-knowledge.graph-algos.algo.skipgram-pairs :as pairs]
            [hive-knowledge.graph-algos.algo.sgns :as sgns]))

(def ^:private clique-a ["a1" "a2" "a3" "a4"])
(def ^:private clique-b ["b1" "b2" "b3" "b4"])

(defn- clique-walks
  "Walks that never leave their clique: every rotation of each clique,
   repeated, so each node co-occurs with every clique mate."
  [clique]
  (for [_ (range 6)
        r (range (count clique))]
    (vec (take 8 (drop r (cycle clique))))))

(def ^:private two-clique-corpus
  (vec (concat (clique-walks clique-a) (clique-walks clique-b))))

(defn- mean-cos [emb pairs]
  (/ (reduce + (map (fn [[x y]] (n2v/cosine-similarity (emb x) (emb y))) pairs))
     (count pairs)))

(defn- separation
  "Mean intra-clique cosine minus mean inter-clique cosine."
  [emb]
  (let [intra (concat (for [x clique-a y clique-a :when (not= x y)] [x y])
                      (for [x clique-b y clique-b :when (not= x y)] [x y]))
        inter (for [x clique-a y clique-b] [x y])]
    (- (mean-cos emb intra) (mean-cos emb inter))))

(defn training-contract
  "Train on the two-clique corpus with `seed`; report shape and separation."
  [{:keys [seed dim]}]
  (let [sampled (pairs/sample-pairs two-clique-corpus 2 5 seed)
        emb (sgns/train sampled {:dim dim :epochs 20 :seed seed})]
    {:nodes (set (keys emb))
     :dims (set (map alength (vals emb)))
     :separation (separation emb)}))

(deftrifecta sgns-separates-two-cliques
  hive-knowledge.graph-algos.algo.sgns-test/training-contract
  {:cases {:seed-17 {:seed 17 :dim 8}
           :seed-42 {:seed 42 :dim 16}}
   :gen (gen/fmap (fn [seed] {:seed seed :dim 8}) (gen/choose 0 10000))
   :pred (fn [{:keys [nodes dims separation]}]
           (and (= nodes (set (concat clique-a clique-b)))
                (= 1 (count dims))
                (> separation 0.5)))
   :num-tests 10
   :mutations [["collapsed" (fn [_] {:nodes (set (concat clique-a clique-b))
                                     :dims #{8} :separation 0.0})]
               ["drops-node" (fn [_] {:nodes (set clique-a) :dims #{8}
                                      :separation 1.0})]]
   :assert (fn []
             (let [out (training-contract {:seed 17 :dim 8})]
               (is (= (set (concat clique-a clique-b)) (:nodes out))
                   "every node of the corpus gets a vector")
               (is (= #{8} (:dims out)))
               (is (> (:separation out) 0.5)
                   "clique mates end closer than strangers")))})

(deftest same-seed-same-vectors
  (let [sampled (pairs/sample-pairs two-clique-corpus 2 5 7)
        a (sgns/train sampled {:dim 8 :epochs 3 :seed 7})
        b (sgns/train sampled {:dim 8 :epochs 3 :seed 7})
        c (sgns/train sampled {:dim 8 :epochs 3 :seed 8})]
    (is (= (update-vals a vec) (update-vals b vec)))
    (is (not= (update-vals a vec) (update-vals c vec)))))

(deftest embed-corpus-chains-sampler-and-trainer
  (let [emb (sgns/embed-corpus two-clique-corpus {:window 2 :negatives 5
                                                  :dim 8 :epochs 20 :seed 3})]
    (is (= (set (concat clique-a clique-b)) (set (keys emb))))
    (is (> (separation emb) 0.5))))

(deftest edge-cases
  (testing "no pairs gives no vectors"
    (is (= {} (sgns/train {:positive [] :negative []} {:dim 4 :seed 1}))))
  (testing "invalid hyperparameters are rejected before allocation"
    (is (thrown? clojure.lang.ExceptionInfo
                 (sgns/train {:positive [] :negative []} {:dim 0 :seed 1})))
    (is (thrown? clojure.lang.ExceptionInfo
                 (sgns/train {:positive [] :negative []} {:dim 4 :epochs -1 :seed 1})))
    (is (thrown? clojure.lang.ExceptionInfo
                 (sgns/train {:positive [] :negative []} {:dim 4 :lr 0.0 :seed 1})))))
