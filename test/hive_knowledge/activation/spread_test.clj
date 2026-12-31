;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.activation.spread-test
  "The `:spread` resolution strategy and the bounds that make it affordable.

   Every stub here implements `IEdgeSource`, the port the walk resolves
   through, and the RECORDING one is the point: the caps and the breadth-first
   order are claims about WHICH NODES WERE VISITED, and no redefinition of
   `lookup/adjacent-edges` can report that."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.activation.resolver :as resolver]
            [hive-knowledge.activation.spread :as spread]))

;; =============================================================================
;; Edge-source stubs — the PORT, never the KG
;; =============================================================================

(defn edge
  "A KG edge in the namespaced spelling the real store emits."
  ([from to rel] (edge from to rel 1.0))
  ([from to rel conf]
   {:kg-edge/from from :kg-edge/to to
    :kg-edge/relation rel :kg-edge/confidence conf}))

(defrecord MapEdgeSource [m]
  spread/IEdgeSource
  (-incident [_ node-id] (get m node-id [])))

(defrecord RecordingEdgeSource [inner asked]
  spread/IEdgeSource
  (-incident [_ node-id]
    (swap! asked conj node-id)
    (spread/-incident inner node-id)))

(defrecord ThrowingEdgeSource []
  spread/IEdgeSource
  (-incident [_ _] (throw (ex-info "KG is down" {}))))

(defn recording
  "[source atom] — `source` wrapped so every node it is asked about is recorded
   in visit order."
  [m]
  (let [asked (atom [])]
    [(->RecordingEdgeSource (->MapEdgeSource m) asked) asked]))

(def chain
  "a -refines-> b -implements-> c, plus a -depends-on-> d, plus one
   statistical edge a -co-accessed-> noise."
  {"a" [(edge "a" "b" :refines)
        (edge "a" "d" :depends-on)
        (edge "a" "noise" :co-accessed)]
   "b" [(edge "b" "c" :implements)]})

;; =============================================================================
;; The ring
;; =============================================================================

(deftest seeds-are-not-proposals
  (testing "the ring never contains a seed: a seed is an input, not a finding"
    (binding [spread/*edge-source* (->MapEdgeSource chain)]
      (is (every? #(not= "a" (:id %)) (spread/ring ["a"] {} 9))))))

(deftest ring-carries-id-score-and-via
  (binding [spread/*edge-source* (->MapEdgeSource chain)]
    (let [r (spread/ring ["a"] {} 9)]
      (testing "one hop reaches b and d, and not the statistical neighbour"
        (is (= ["b" "d"] (mapv :id r))))
      (testing "each proposal names the relation that reached it"
        (is (= [:refines :depends-on] (mapv :via r))))
      (testing "scores are ordered strongest first"
        (is (apply >= (mapv :score r)))))))

(deftest via-names-the-edge-that-carried-the-activation
  (testing "at depth 2, b is explained by its edge to the SEED, not by its
            heavier edge to something further out"
    (binding [spread/*edge-source* (->MapEdgeSource chain)]
      (let [by-id (into {} (map (juxt :id identity)) (spread/ring ["a"] {:bounds {:depth 2}} 9))]
        ;; b->c is weight 1.0 (:implements) and b->a is 0.8 (:refines); ranking
        ;; by raw weight would answer :implements and point away from the task.
        (is (= :refines (:via (get by-id "b"))))
        (is (= :implements (:via (get by-id "c"))))))))

;; =============================================================================
;; The bounds — asserted on what was VISITED, not only on what came back
;; =============================================================================

(deftest depth-bounds-the-walk
  (testing "depth 1 asks only about the seeds; depth 2 asks about their neighbours"
    (let [[src asked] (recording chain)]
      (binding [spread/*edge-source* src]
        (spread/spread-from ["a"] {} 9)
        (is (= ["a"] @asked)))
      (reset! asked [])
      (binding [spread/*edge-source* src]
        (spread/spread-from ["a"] {:bounds {:depth 2}} 9)
        (is (= ["a" "b" "d"] @asked)
            "the whole first hop is expanded before the second begins")))))

(deftest per-node-edge-cap-short-circuits
  (testing "a cap of 1 keeps one edge of a node that has three"
    (binding [spread/*edge-source* (->MapEdgeSource chain)]
      (is (= ["b"] (mapv :id (spread/ring ["a"] {:bounds {:per-node-edge-cap 1}} 9))))
      (is (= ["b" "d"] (mapv :id (spread/ring ["a"] {:bounds {:per-node-edge-cap 2}} 9)))))))

(deftest seed-cap-bounds-the-starting-set
  (testing "only the first seed-cap seeds are ever asked about"
    (let [[src asked] (recording chain)]
      (binding [spread/*edge-source* src]
        (spread/spread-from ["a" "b" "c" "d"] {:bounds {:seed-cap 2}} 9)
        (is (= ["a" "b"] @asked))))))

(deftest a-cycle-costs-one-visit
  (testing "a node already expanded is never expanded again"
    (let [[src asked] (recording {"x" [(edge "x" "y" :refines)]
                                  "y" [(edge "y" "x" :refines)]})]
      (binding [spread/*edge-source* src]
        (spread/spread-from ["x"] {:bounds {:depth 4}} 9)
        (is (= ["x" "y"] @asked))))))

;; =============================================================================
;; The statistical tier
;; =============================================================================

(deftest statistical-tier-is-excluded-by-default
  (testing "a co-accessed neighbour does not ride an ordinary spread"
    (binding [spread/*edge-source* (->MapEdgeSource chain)]
      (is (not (contains? (set (mapv :id (spread/ring ["a"] {} 9))) "noise"))))))

(deftest opting-into-the-statistical-tier-needs-the-threshold-too
  (testing "naming :relations alone resolves to the seeds and NOTHING else,
            which is the documented trap: one co-accessed hop scores 0.17
            against a 0.25 floor"
    (binding [spread/*edge-source* (->MapEdgeSource chain)]
      (is (empty? (spread/ring ["a"] {:relations [:co-accessed]} 9)))
      (is (= ["noise"]
             (mapv :id (spread/ring ["a" ] {:relations [:co-accessed]
                                            :activation {:min-activation 0.15}} 9)))))))

;; =============================================================================
;; Totality — a spread that cannot look degrades, it does not throw
;; =============================================================================

(deftest no-seeds-is-empty-not-an-error
  (binding [spread/*edge-source* (->MapEdgeSource chain)]
    (is (= [] (spread/spread-from [] {} 9)))
    (is (= [] (spread/ring [] {} 9)))))

(deftest an-unreachable-graph-degrades-to-the-seeds
  (testing "every edge lookup throwing costs the ring, never the pins"
    (binding [spread/*edge-source* (->ThrowingEdgeSource)]
      (is (= ["a"] (spread/spread-from ["a"] {} 9)))
      (is (= [] (spread/ring ["a"] {} 9))))))

(deftest an-isolated-seed-is-still-a-seed
  (binding [spread/*edge-source* (->MapEdgeSource {})]
    (is (= ["lonely"] (spread/spread-from ["lonely"] {} 9)))))

(deftest limit-is-honoured
  (binding [spread/*edge-source* (->MapEdgeSource chain)]
    (is (= 1 (count (spread/ring ["a"] {:bounds {:depth 2}} 1))))
    (is (= 2 (count (spread/spread-from ["a"] {:bounds {:depth 2}} 2))))))

;; =============================================================================
;; Registration — the method exists because this namespace was loaded
;; =============================================================================

(deftest spread-registers-itself-on-the-resolver
  (testing "requiring this strategy is what makes {:kind :spread} resolvable"
    (is (contains? (methods resolver/resolve-ids) :spread))))
