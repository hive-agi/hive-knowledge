;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.synthetic-quality-trifecta-test
  "Trifecta contract for the PURE conductance scorer (GAV2-X.3).

   Subject: synthetic-quality/conductances-for-synthetics — the single-pass,
   inverted-index scorer with DERIVED complement volume. This is the tricky
   math the whole X.3 catchup filter rests on, so it is locked here before the
   effectful loop that consumes it (see loop-conductance-test — the effect
   stratum above this pure stratum).

   Facets:
   - golden:   rounded phi(S) per fixture, analytically hand-checked
   - property: phi in [0,1] cup {nil}, keys cover exactly the input synthetics,
               and phi is invariant under edge direction flip (undirected phi)
   - mutation: out-of-range / non-covering / direction-sensitive impls caught

   Hand-checked reference (two triangles a-b-c, x-y-z joined by bridge c-x,
   7 unit :refines edges -> 2W = 14):
     S={a,b,c}     internal 3*2w=6, boundary c-x -> cut 1, vol 7; vol_out 7
                   phi = 1/min(7,7) = 1/7 ~ 0.142857
     S={c,x,y,z}   internal x-y,y-z,z-x,c-x =4*2w=8, boundary b-c,c-a -> cut 2,
                   vol 10; vol_out 4 -> phi = 2/min(10,4) = 0.5
     S=V (whole)   vol_out 0 -> phi nil (unscoreable)
     S=empty       no volume -> phi nil"
  (:require [clojure.test :refer [is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-knowledge.graph.synthetic-quality :as q]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-knowledge.graph-algos.protocols :as p]))

(def ^:private weights (adapters/make-default-weights))
(defn- weight-of [rel] (p/-weight weights rel))

;; -- fixtures -----------------------------------------------------------------

(defn- E [from to] {:from from :to to :relation :refines :confidence 1.0})

(def ^:private two-triangles
  [(E "a" "b") (E "b" "c") (E "c" "a")
   (E "x" "y") (E "y" "z") (E "z" "x")
   (E "c" "x")])                                   ;; bridge

(defn- S [id members] {:kg-synthetic/id id :kg-synthetic/members (set members)})

(def ^:private cases
  {:empty         {:edges [] :synthetics []}
   :cohesive      {:edges two-triangles :synthetics [(S "S1" ["a" "b" "c"])]}
   :leaky         {:edges two-triangles :synthetics [(S "S3" ["c" "x" "y" "z"])]}
   :disjoint      {:edges two-triangles :synthetics [(S "S1" ["a" "b" "c"])
                                                     (S "S2" ["x" "y" "z"])]}
   :whole-graph   {:edges two-triangles :synthetics [(S "SW" ["a" "b" "c" "x" "y" "z"])]}
   :empty-members {:edges two-triangles :synthetics [(S "SE" [])]}
   :overlapping   {:edges two-triangles :synthetics [(S "S1" ["a" "b" "c"])
                                                     (S "S3" ["c" "x" "y" "z"])]}})

;; -- helpers ------------------------------------------------------------------

(defn- r6 [x] (when x (/ (Math/round (* (double x) 1.0e6)) 1.0e6)))
(defn- round-map [m] (into (sorted-map) (map (fn [[k v]] [k (r6 v)]) m)))
(defn- flip [edges] (mapv (fn [e] (assoc e :from (:to e) :to (:from e))) edges))
(defn- in-range? [v] (or (nil? v) (<= 0.0 (double v) 1.0)))

;; -- subject under contract ---------------------------------------------------

(defn score-contract
  "Pure contract projection of the conductance scorer: rounded phi map plus the
   scorer's three structural invariants as booleans."
  [{:keys [edges synthetics]}]
  (let [phi      (q/conductances-for-synthetics edges weight-of synthetics)
        phi-flip (q/conductances-for-synthetics (flip edges) weight-of synthetics)]
    {:phi              (round-map phi)
     :all-in-range?    (every? in-range? (vals phi))
     :covers-inputs?   (= (set (keys phi)) (set (map :kg-synthetic/id synthetics)))
     :flip-invariant?  (= phi phi-flip)}))

(defn- contract-shape-ok?
  [out]
  (and (map? (:phi out))
       ;; the scorer's invariants must ALWAYS hold
       (true? (:all-in-range? out))
       (true? (:covers-inputs? out))
       (true? (:flip-invariant? out))))

(def ^:private gen-case (gen/elements (vals cases)))

(defn- assert-contract-cases
  []
  ;; empty -> no synthetics, all invariants trivially hold
  (is (= {:phi {} :all-in-range? true :covers-inputs? true :flip-invariant? true}
         (score-contract (:empty cases))))
  ;; cohesive triangle bleeding one bridge edge -> phi = 1/7
  (is (= (r6 (/ 1.0 7.0)) (get-in (score-contract (:cohesive cases)) [:phi "S1"])))
  ;; leaky 4-node cluster -> phi = 0.5
  (is (= 0.5 (get-in (score-contract (:leaky cases)) [:phi "S3"])))
  ;; disjoint mirror clusters score identically (symmetry)
  (let [{:keys [phi]} (score-contract (:disjoint cases))]
    (is (= (get phi "S1") (get phi "S2")))
    (is (= (r6 (/ 1.0 7.0)) (get phi "S1"))))
  ;; whole graph + empty members are unscoreable -> nil (never punished, never NaN)
  (is (nil? (get-in (score-contract (:whole-graph cases))   [:phi "SW"])))
  (is (nil? (get-in (score-contract (:empty-members cases)) [:phi "SE"])))
  ;; a single pass scores multiple (overlapping) synthetics correctly
  (let [{:keys [phi]} (score-contract (:overlapping cases))]
    (is (= (r6 (/ 1.0 7.0)) (get phi "S1")))
    (is (= 0.5 (get phi "S3")))))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta conductance-scorer-contract
  hive-knowledge.graph.synthetic-quality-trifecta-test/score-contract
  {:golden-path   "test/golden/graph-algos/conductance.edn"
   :cases         cases
   :gen           gen-case
   :pred          contract-shape-ok?
   :property-type :pred
   :num-tests     100
   ;; deftest-mutations rebinds the subject var via alter-var-root, so mutants
   ;; are self-contained constants that each violate exactly one invariant.
   :mutations
   [["out-of-range"
     (fn [_] {:phi {"S1" 1.5} :all-in-range? false :covers-inputs? true :flip-invariant? true})]
    ["not-covering"
     (fn [_] {:phi {} :all-in-range? true :covers-inputs? false :flip-invariant? true})]
    ["direction-sensitive"
     (fn [_] {:phi {"S1" 0.5} :all-in-range? true :covers-inputs? true :flip-invariant? false})]]
   :assert assert-contract-cases})
