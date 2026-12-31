;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.synthetic-quality-test
  "Pure-math tests for the conductance scorer (no KG / IO).

   Covers:
   - hand-computed fixture (triangle + 2 boundary edges)
   - direction-flip invariance (phi ignores edge direction)
   - phi in [0,1] on random graphs
   - weight-scaling invariance (w*3 -> same phi)
   - vol-out identity: vol(complement) = 2W_total - vol(S)
   - inverted-index scorer == brute-force reference on random graphs
   - min-vol 0 -> phi nil (unscoreable)
   - ConductanceLoop construction (loop-name, arities)"
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.graph.synthetic-quality :as quality]
            [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.synth.loop-conductance :as loop-cond]))

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- approx=
  ([a b] (approx= a b 1e-9))
  ([a b eps]
   (cond
     (and (nil? a) (nil? b)) true
     (or (nil? a) (nil? b))  false
     :else (< (Math/abs (- (double a) (double b))) eps))))

(def ^:private unit-weight (fn [_rel] 1.0))

(defn- flip-edges
  [edges]
  (mapv (fn [{:keys [from to] :as e}] (assoc e :from to :to from)) edges))

(defn- brute-stats
  "Brute-force reference: classify EVERY edge against ONE member set,
   accumulating cut / vol-in / vol-out directly (no derived complement)."
  [edges weight-fn mset]
  (reduce
   (fn [acc {:keys [from to relation confidence] :or {confidence 1.0}}]
     (let [w (* (or (weight-fn relation) 0.0) confidence)]
       (if (and from to (pos? w))
         (let [fin? (contains? mset from)
               tin? (contains? mset to)]
           (cond
             (and fin? tin?) (update acc :vol-in + (* 2.0 w))
             (or fin? tin?)  (-> acc
                                 (update :cut + w)
                                 (update :vol-in + w)
                                 (update :vol-out + w))
             :else           (update acc :vol-out + (* 2.0 w))))
         acc)))
   {:cut 0.0 :vol-in 0.0 :vol-out 0.0}
   edges))

(defn- brute-phi
  [edges weight-fn mset]
  (let [{:keys [cut vol-in vol-out]} (brute-stats edges weight-fn mset)
        denom (min vol-in vol-out)]
    (when (pos? denom) (/ cut denom))))

(defn- random-graph
  "Deterministic (seeded) random edge seq over n string nodes."
  [seed n-nodes n-edges]
  (let [rnd   (java.util.Random. (long seed))
        nodes (mapv #(str "n" %) (range n-nodes))]
    (vec (for [_ (range n-edges)]
           {:from       (nodes (.nextInt rnd n-nodes))
            :to         (nodes (.nextInt rnd n-nodes))
            :relation   :refines
            :confidence (+ 0.1 (* 0.9 (.nextDouble rnd)))}))))

(defn- random-synthetics
  [seed n-nodes k size]
  (let [rnd   (java.util.Random. (long seed))
        nodes (mapv #(str "n" %) (range n-nodes))]
    (mapv (fn [i]
            {:kg-synthetic/id      (str "s" i)
             :kg-synthetic/members (vec (distinct
                                         (for [_ (range size)]
                                           (nodes (.nextInt rnd n-nodes)))))})
          (range k))))

;; =============================================================================
;; Hand-computed fixture
;; =============================================================================
;;
;; M = #{a b c}; all weights 1.0 (unit weight-fn, confidence 1.0):
;;   internal: a->b, b->c, c->a   (triangle)
;;   boundary: a->x, b->y
;;   external: x->y
;;
;; vol(S)    = 3 internal * 2w (=6) + 2 boundary * w (=2) = 8
;; vol(V\S)  = 1 external * 2w (=2) + 2 boundary * w (=2) = 4
;; 2W_total  = 2 * (3 + 2 + 1)                            = 12 = 8 + 4  [identity]
;; cut       = 2
;; phi       = cut / min(8, 4) = 2/4 = 0.5

(def ^:private triangle-edges
  [{:from "a" :to "b" :relation :refines}
   {:from "b" :to "c" :relation :refines}
   {:from "c" :to "a" :relation :refines}
   {:from "a" :to "x" :relation :refines}
   {:from "b" :to "y" :relation :refines}
   {:from "x" :to "y" :relation :refines}])

(def ^:private triangle-synth
  {:kg-synthetic/id "tri" :kg-synthetic/members ["a" "b" "c"]})

(deftest hand-computed-triangle-fixture
  (testing "phi = 0.5 for triangle community with 2 boundary edges"
    (let [result (quality/conductances-for-synthetics
                  triangle-edges unit-weight [triangle-synth])]
      (is (approx= 0.5 (get result "tri"))))))

(deftest vol-out-identity
  (testing "vol(complement) accumulated directly equals 2W_total - vol(S)"
    (let [{:keys [vol-in vol-out]} (brute-stats triangle-edges unit-weight #{"a" "b" "c"})
          total-2w (reduce + (map (fn [_] 2.0) triangle-edges))]
      (is (approx= 8.0 vol-in))
      (is (approx= 4.0 vol-out))
      (is (approx= 12.0 total-2w))
      (is (approx= vol-out (- total-2w vol-in))
          "identity vol-out = 2W - vol-in holds on the fixture"))
    (let [edges  (random-graph 7 25 90)
          mset   (set (map #(str "n" %) (range 8)))
          {:keys [vol-in vol-out]} (brute-stats edges unit-weight mset)
          total-2w (reduce + (map (fn [{:keys [confidence]}] (* 2.0 confidence)) edges))]
      (is (approx= vol-out (- total-2w vol-in))
          "identity vol-out = 2W - vol-in holds on a random graph"))))

;; =============================================================================
;; Properties
;; =============================================================================

(deftest direction-flip-invariance
  (testing "reversing every edge leaves phi unchanged"
    (let [synths  (conj (random-synthetics 11 20 4 6) triangle-synth)
          edges   (into triangle-edges (random-graph 13 20 60))
          forward (quality/conductances-for-synthetics edges unit-weight synths)
          flipped (quality/conductances-for-synthetics (flip-edges edges) unit-weight synths)]
      (is (= (set (keys forward)) (set (keys flipped))))
      (doseq [[sid phi] forward]
        (is (approx= phi (get flipped sid))
            (str "phi direction-independent for " sid))))))

(deftest phi-in-unit-interval
  (testing "every scored phi lies in [0,1]"
    (let [edges  (random-graph 17 30 120)
          synths (random-synthetics 19 30 6 7)
          result (quality/conductances-for-synthetics edges unit-weight synths)]
      (is (= (count synths) (count result)) "every input synthetic gets an entry")
      (doseq [[sid phi] result
              :when phi]
        (is (<= 0.0 phi 1.0) (str "phi out of [0,1] for " sid))))))

(deftest weight-scaling-invariance
  (testing "scaling all weights by 3 leaves phi unchanged"
    (let [edges   (into triangle-edges (random-graph 23 20 50))
          synths  (conj (random-synthetics 29 20 3 5) triangle-synth)
          w1      unit-weight
          w3      (fn [rel] (* 3.0 (w1 rel)))
          base    (quality/conductances-for-synthetics edges w1 synths)
          scaled  (quality/conductances-for-synthetics edges w3 synths)]
      (doseq [[sid phi] base]
        (is (approx= phi (get scaled sid))
            (str "phi scale-invariant for " sid))))))

(deftest matches-brute-force-reference
  (testing "inverted-index scorer == brute-force per-synthetic reference"
    (let [edges  (random-graph 31 25 100)
          synths (random-synthetics 37 25 5 6)
          result (quality/conductances-for-synthetics edges unit-weight synths)]
      (doseq [{sid :kg-synthetic/id members :kg-synthetic/members} synths]
        (is (approx= (brute-phi edges unit-weight (set members))
                     (get result sid))
            (str "scorer matches brute force for " sid))))))

;; =============================================================================
;; Unscoreable (min-vol 0) -> nil
;; =============================================================================

(deftest unscoreable-synthetics-are-nil
  (let [all-nodes ["a" "b" "c" "x" "y"]
        synths [{:kg-synthetic/id "empty" :kg-synthetic/members []}
                {:kg-synthetic/id "whole-graph" :kg-synthetic/members all-nodes}
                {:kg-synthetic/id "disconnected" :kg-synthetic/members ["zz"]}
                triangle-synth]
        result (quality/conductances-for-synthetics triangle-edges unit-weight synths)]
    (testing "empty member set -> nil (vol(S) = 0)"
      (is (contains? result "empty"))
      (is (nil? (get result "empty"))))
    (testing "members = whole graph -> nil (vol(complement) = 0)"
      (is (contains? result "whole-graph"))
      (is (nil? (get result "whole-graph"))))
    (testing "members with no incident edges -> nil (vol(S) = 0)"
      (is (contains? result "disconnected"))
      (is (nil? (get result "disconnected"))))
    (testing "scoreable synthetic still scored alongside unscoreable ones"
      (is (approx= 0.5 (get result "tri"))))))

;; =============================================================================
;; ConductanceLoop construction (pure — no -run, which needs the KG)
;; =============================================================================

(deftest conductance-loop-construction
  (testing "0-arity and 1-arity factories build an ISynthLoop named :conductance"
    (let [l0 (loop-cond/make-loop)
          l1 (loop-cond/make-loop {:weights {:refines 0.9}})]
      (is (satisfies? p/ISynthLoop l0))
      (is (satisfies? p/ISynthLoop l1))
      (is (= :conductance (p/-loop-name l0)))
      (is (= :conductance (p/-loop-name l1))))))