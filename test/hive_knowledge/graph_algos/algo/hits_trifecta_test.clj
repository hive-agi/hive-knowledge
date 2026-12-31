;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.hits-trifecta-test
  "Trifecta contract for hand-rolled HITS hubs & authorities (Kleinberg 1998).

   jgrapht 1.5.3 ships no HITS, so algo/hits.clj is a pure power-iteration impl.
   This locks its behaviour against the algorithm's structural invariants.

   Facets:
   - golden:   stable hub/auth vectors (rounded 1e-6) per fixture graph
   - property: subject is total and honours the HITS invariants over the known
               graphs — every pure sink has hub 0, every pure source has auth 0,
               vectors stay L2-normalised, and scores are always finite
   - mutation: broken finiteness / sink / source / normalisation impls are caught

   Reference-parity coverage (kanban GAV2-CAVEAT-HITS-PARITY):
   (1) property — sink→hub≈0 / source→auth≈0 on DAGs (path, star, bipartite)
   (2) golden   — analytically hand-checked values (path4 & cycle3 = 1/√3,
                  star hub=1, bipartite = 1/√2), frozen as the reference snapshot
   (3) stress   — max-iter cap forces :converged? false with NO NaN/inf
   (4) direction — sink auth > source auth (the substance of an AlphaCentrality
                   directional cross-check, without pulling jgrapht into a pure test)"
  (:require [clojure.test :refer [is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-knowledge.graph-algos.algo.hits :as hits]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-knowledge.graph-algos.protocols :as p]
            [hive-dsl.result :as r]))

(def ^:private weights (adapters/make-default-weights))
(defn- weight-of [rel] (p/-weight weights rel))

;; ── fixtures ─────────────────────────────────────────────────────────────────

(defn- E [from to] {:from from :to to :relation :refines :confidence 1.0})

(def ^:private path4      [(E "a" "b") (E "b" "c") (E "c" "d")])      ;; a→b→c→d
(def ^:private cycle3     [(E "a" "b") (E "b" "c") (E "c" "a")])      ;; a→b→c→a
(def ^:private star       [(E "h" "x") (E "h" "y") (E "h" "z")])      ;; hub → 3 sinks
(def ^:private bipartite  [(E "a" "c") (E "a" "d") (E "b" "c") (E "b" "d")]) ;; a,b → c,d
(def ^:private two-comp   (into path4 [(E "p" "q") (E "q" "p")]))     ;; path + 2-cycle

(def ^:private cases
  {:empty      {:edges []}
   :path4      {:edges path4}
   :cycle3     {:edges cycle3}
   :star       {:edges star}
   :bipartite  {:edges bipartite}
   :two-comp   {:edges two-comp}
   ;; convergence stress: cap iterations below the fixed point
   :under-iter {:edges path4 :opts {:max-iter 1}}})

;; ── helpers ──────────────────────────────────────────────────────────────────

(defn- finite? [x] (and (not (Double/isNaN x)) (not (Double/isInfinite x))))
(defn- l2-norm [m] (Math/sqrt (reduce + 0.0 (map (fn [x] (* x x)) (vals m)))))
(defn- r6 [x] (/ (Math/round (* (double x) 1.0e6)) 1.0e6))
(defn- round-map [m] (into (sorted-map) (map (fn [[k v]] [k (r6 v)]) m)))

(defn- raw-adjacency
  "out/in/nodes over the fixture edges (all weights positive → nothing dropped)."
  [edges]
  (reduce (fn [{:keys [out in nodes]} {:keys [from to]}]
            {:out   (update out from (fnil conj #{}) to)
             :in    (update in  to   (fnil conj #{}) from)
             :nodes (conj nodes from to)})
          {:out {} :in {} :nodes #{}} edges))

;; ── subject under contract ───────────────────────────────────────────────────

(defn run-hits-contract
  "Pure contract projection of a HITS run: convergence, node count, rounded
   hub/auth vectors, and the algorithm's structural invariants as booleans."
  [{:keys [edges opts]}]
  (let [res (hits/compute edges weight-of opts)]
    (if (r/err? res)
      {:status :error :error (:error res)}
      (let [{:keys [hub auth iters converged?]} (:ok res)
            {:keys [out in nodes]} (raw-adjacency edges)
            scores   (concat (vals hub) (vals auth))
            eps      1.0e-9
            sinks    (filter #(empty? (get out %)) nodes)
            sources  (filter #(empty? (get in %)) nodes)
            unit-ok? (fn [n] (or (< (Math/abs (double n)) eps)
                                 (< (Math/abs (- (double n) 1.0)) 1.0e-6)))]
        {:status             :ok
         :converged?         converged?
         :iters              iters
         :n                  (count nodes)
         :finite?            (every? finite? scores)
         :sinks-zero-hub?    (every? #(< (Math/abs (double (get hub % 0.0))) eps) sinks)
         :sources-zero-auth? (every? #(< (Math/abs (double (get auth % 0.0))) eps) sources)
         :unit-norm?         (and (unit-ok? (l2-norm hub)) (unit-ok? (l2-norm auth)))
         :hub                (round-map hub)
         :auth               (round-map auth)}))))

(defn- contract-shape-ok?
  [out]
  (and (= :ok (:status out))
       (boolean? (:converged? out))
       ;; the HITS structural invariants must ALWAYS hold, at any iteration count
       (true? (:finite? out))
       (true? (:sinks-zero-hub? out))
       (true? (:sources-zero-auth? out))
       (true? (:unit-norm? out))))

(def ^:private gen-case (gen/elements (vals cases)))

(defn- assert-contract-cases
  []
  (let [v3 (r6 (/ 1.0 (Math/sqrt 3.0)))
        v2 (r6 (/ 1.0 (Math/sqrt 2.0)))]
    ;; empty graph → trivial converged partition
    (is (= {:status :ok :converged? true :iters 0 :n 0 :finite? true
            :sinks-zero-hub? true :sources-zero-auth? true :unit-norm? true
            :hub {} :auth {}}
           (run-hits-contract (:empty cases))))
    ;; path a→b→c→d: source a auth 0, sink d hub 0, interior = 1/√3
    (let [o (run-hits-contract (:path4 cases))]
      (is (true? (:converged? o)))
      (is (= 4 (:n o)))
      (is (= 0.0 (get-in o [:hub "d"])))
      (is (= 0.0 (get-in o [:auth "a"])))
      (is (= v3 (get-in o [:hub "a"])))
      (is (= v3 (get-in o [:auth "d"]))))
    ;; directed cycle → perfectly symmetric, all scores 1/√3
    (let [o (run-hits-contract (:cycle3 cases))]
      (is (= {"a" v3 "b" v3 "c" v3} (:hub o)))
      (is (= {"a" v3 "b" v3 "c" v3} (:auth o))))
    ;; star: hub concentrates on the centre, authority spreads to the leaves
    (let [o (run-hits-contract (:star cases))]
      (is (= 1.0 (get-in o [:hub "h"])))
      (is (= 0.0 (get-in o [:auth "h"])))
      (is (every? #(= 0.0 (get-in o [:hub %])) ["x" "y" "z"]))
      (is (every? #(= v3 (get-in o [:auth %])) ["x" "y" "z"])))
    ;; bipartite a,b → c,d: pure sources hub 1/√2, pure sinks auth 1/√2
    (let [o (run-hits-contract (:bipartite cases))]
      (is (= v2 (get-in o [:hub "a"])))
      (is (= v2 (get-in o [:auth "c"]))))
    ;; directional consistency (AlphaCentrality proxy): sink out-ranks source
    (let [o (run-hits-contract (:path4 cases))]
      (is (> (get-in o [:auth "d"]) (get-in o [:auth "a"])))
      (is (> (get-in o [:hub "a"]) (get-in o [:hub "d"]))))
    ;; convergence stress: iteration cap → not converged, still finite, no NaN
    (let [o (run-hits-contract (:under-iter cases))]
      (is (false? (:converged? o)))
      (is (true? (:finite? o)))
      (is (true? (:sinks-zero-hub? o))))))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta hits-parity-contract
  hive-knowledge.graph-algos.algo.hits-trifecta-test/run-hits-contract
  {:golden-path   "test/golden/graph-algos/hits.edn"
   :cases         cases
   :gen           gen-case
   :pred          contract-shape-ok?
   :property-type :pred
   :num-tests     100
   ;; NOTE: deftest-mutations rebinds the subject var via alter-var-root, so a
   ;; mutant MUST NOT call run-hits-contract (that would recurse into itself).
   ;; Each mutant is a self-contained constant that violates exactly one invariant.
   :mutations
   [["not-finite"
     (fn [_] {:status :ok :converged? true :iters 2 :n 4 :finite? false
              :sinks-zero-hub? true :sources-zero-auth? true :unit-norm? true
              :hub {} :auth {}})]
    ["sink-has-hub"
     (fn [_] {:status :ok :converged? true :iters 2 :n 4 :finite? true
              :sinks-zero-hub? false :sources-zero-auth? true :unit-norm? true
              :hub {} :auth {}})]
    ["source-has-auth"
     (fn [_] {:status :ok :converged? true :iters 2 :n 4 :finite? true
              :sinks-zero-hub? true :sources-zero-auth? false :unit-norm? true
              :hub {} :auth {}})]
    ["not-normalised"
     (fn [_] {:status :ok :converged? true :iters 2 :n 4 :finite? true
              :sinks-zero-hub? true :sources-zero-auth? true :unit-norm? false
              :hub {} :auth {}})]]
   :assert assert-contract-cases})
