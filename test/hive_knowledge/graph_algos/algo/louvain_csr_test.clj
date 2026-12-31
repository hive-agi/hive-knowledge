;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.louvain-csr-test
  "Equivalence of the snapshot Louvain kernel (algo.louvain-csr) with the
   map-based reference (algo.louvain): same partition up to label renaming,
   the SAME labels, iters and community count, and modularity within 1e-9,
   on generated graphs and on the edge cases the reference defines:

   - empty graph and an all-cut graph: {:labels {} :communities 0 :iters 0};
   - single node: a lone self-loop is one node in its own community;
   - self-loops: kept, counted twice in degree and once in m, never a move
     candidate (the reference's rule, which the snapshot reproduces);
   - duplicate arcs: their weights sum;
   - disconnected components: never merged;
   - zero and negative weights (weight-fn or confidence): the arc is dropped,
     and a node reached only through such arcs is absent from :labels.
   No with-redefs: both kernels are called directly."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-knowledge.graph-algos.algo.louvain :as reference]
            [hive-knowledge.graph-algos.algo.louvain-csr :as sut]
            [hive-knowledge.graph-algos.schema :as gs]
            [hive-knowledge.graph-algos.snapshot :as snap]
            [malli.core :as m]))

(def ^:private table {:refines 1.0 :depends-on 0.8 :implements 0.7 :relates 0.5
                      :cut 0.0 :negative -0.4})

(defn- wf [rel] (get table rel))

(defn- partition-of
  "Label map -> set of member sets: the partition, blind to label names."
  [labels]
  (set (map (comp set (partial map key)) (vals (group-by val labels)))))

(defn- equivalent?
  [edges opts]
  (let [r (:ok (reference/detect-communities edges wf opts))
        s (:ok (sut/detect-communities edges wf opts))]
    (and (some? r) (some? s)
         (= (partition-of (:labels r)) (partition-of (:labels s)))
         (= (:labels r) (:labels s))
         (= (:iters r) (:iters s))
         (= (:communities r) (:communities s))
         (let [qr (double (:modularity r)) qs (double (:modularity s))]
           ;; Both answer NaN when (2m)^2 underflows (weights ~1e-160): the
           ;; reference's own value, reproduced, so NaN = NaN counts as equal.
           (or (and (Double/isNaN qr) (Double/isNaN qs))
               (<= (Math/abs (- qr qs)) 1e-9))))))

(def ^:private gen-arc
  "Arcs over a small alphabet, so self-loops, duplicates, components and
   every weight class appear; confidence spans negative to above one."
  (gen/hash-map :from (gen/elements (map #(str "n" %) (range 12)))
                :to (gen/elements (map #(str "n" %) (range 12)))
                :relation (gen/elements (keys table))
                :confidence (gen/double* {:min -0.2 :max 1.2 :NaN? false :infinite? false})))

(def ^:private gen-opts
  (gen/one-of [(gen/return nil)
               (gen/hash-map :resolution (gen/elements [0.5 1.0 1.5 2.0]))
               (gen/hash-map :max-iter (gen/choose 1 4))]))

(defspec same-partition-and-modularity-as-reference 300
  (prop/for-all [edges (gen/vector gen-arc 0 60)
                 opts gen-opts]
    (equivalent? edges opts)))

(def ^:private gen-component-graph
  "Two to four planted dense components with no arc between them."
  (gen/let [k (gen/choose 2 4)
            arcs (gen/vector (gen/tuple (gen/choose 0 3) (gen/choose 0 5) (gen/choose 0 5)
                                        (gen/elements [:refines :depends-on :implements]))
                             10 50)]
    (vec (for [[c a b rel] arcs]
           {:from (str "c" (mod c k) "-" a) :to (str "c" (mod c k) "-" b)
            :relation rel :confidence 1.0}))))

(defspec disconnected-components-match-and-never-merge 100
  (prop/for-all [edges gen-component-graph]
    (and (equivalent? edges nil)
         (every? (fn [members] (= 1 (count (set (map #(subs % 0 2) members)))))
                 (partition-of (:labels (:ok (sut/detect-communities edges wf))))))))

(deftest edge-cases
  (testing "empty graph"
    (is (= {:ok {:labels {} :modularity 0.0 :communities 0 :iters 0}}
           (sut/detect-communities [] wf)
           (reference/detect-communities [] wf))))
  (testing "only cut, zero-confidence and negative arcs: everything dropped"
    (let [edges [{:from "a" :to "b" :relation :cut}
                 {:from "a" :to "c" :relation :refines :confidence 0.0}
                 {:from "b" :to "c" :relation :negative}
                 {:from "c" :to "d" :relation :refines :confidence -1.0}
                 {:from "d" :to "e" :relation :unknown}]]
      (is (= (reference/detect-communities edges wf) (sut/detect-communities edges wf)))
      (is (= {} (get-in (sut/detect-communities edges wf) [:ok :labels])))))
  (testing "single node via a self-loop"
    (let [edges [{:from "a" :to "a" :relation :refines}]]
      (is (equivalent? edges nil))
      (is (= {"a" "a"} (get-in (sut/detect-communities edges wf) [:ok :labels])))))
  (testing "self-loops beside real arcs"
    (is (equivalent? [{:from "a" :to "a" :relation :refines}
                      {:from "a" :to "b" :relation :relates}
                      {:from "b" :to "c" :relation :refines}
                      {:from "c" :to "c" :relation :implements}] nil)))
  (testing "duplicate arcs sum"
    (let [dup [{:from "a" :to "b" :relation :relates} {:from "b" :to "a" :relation :relates}
               {:from "b" :to "c" :relation :refines}]]
      (is (equivalent? dup nil))
      (is (== 1.0 (:m (snap/build [{:from "a" :to "b" :relation :relates}
                                   {:from "b" :to "a" :relation :relates}] wf))))))
  (testing "a node reached only through a dropped arc is absent"
    (is (not (contains? (get-in (sut/detect-communities
                                 [{:from "a" :to "b" :relation :refines}
                                  {:from "b" :to "z" :relation :negative}] wf)
                                [:ok :labels])
                        "z"))))
  (testing "non-string ids: sweep by compare, tie-break by str, as the reference"
    (is (equivalent? [{:from 2 :to 10 :relation :refines} {:from 10 :to 1 :relation :refines}
                      {:from 1 :to 2 :relation :refines} {:from 3 :to 10 :relation :relates}] nil))))

(deftest kernel-shapes
  (let [s   (snap/build [{:from "a" :to "b" :relation :refines}
                         {:from "b" :to "c" :relation :refines}] wf)
        out (sut/local-move s)]
    (is (m/validate gs/LocalMoveResult out))
    (is (m/validate gs/LouvainResult (sut/detect-snapshot s {:resolution 1.0})))
    (is (= 2 (sut/community-count (int-array [0 0 2]))))
    (is (== 0.0 (sut/modularity (snap/build [] wf) (int-array 0))))))
