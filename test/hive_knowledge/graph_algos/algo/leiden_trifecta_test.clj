;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.leiden-trifecta-test
  "Trifecta contract for full Leiden community detection (v1.0).

   Facets:
   - golden:   stable partitions (community count, sizes, rounded Q) per fixture
   - property: subject is total + honors the Leiden invariants over known graphs
               (every community internally connected; Q ≥ Louvain − ε)
   - mutation: broken partition/Q/connectivity impls are caught"
  (:require [clojure.test :refer [is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-knowledge.graph-algos.algo.leiden :as leiden]
            [hive-knowledge.graph-algos.algo.leiden.csr :as csr]
            [hive-knowledge.graph-algos.algo.leiden.kernel :as kernel]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-knowledge.graph-algos.protocols :as p]
            [hive-dsl.result :as r]))

(def ^:private weights (adapters/make-default-weights))
(defn- weight-of [rel] (p/-weight weights rel))

;; ── fixtures ─────────────────────────────────────────────────────────────────

(def ^:private triangle
  [{:from "a" :to "b" :relation :refines} {:from "b" :to "c" :relation :refines}
   {:from "c" :to "a" :relation :refines}])

(def ^:private two-triangles
  [{:from "a" :to "b" :relation :refines} {:from "b" :to "c" :relation :refines}
   {:from "c" :to "a" :relation :refines}
   {:from "x" :to "y" :relation :refines} {:from "y" :to "z" :relation :refines}
   {:from "z" :to "x" :relation :refines}
   {:from "c" :to "x" :relation :refines}])

(def ^:private two-cluster
  [{:from "A" :to "B" :relation :refines :confidence 1.0}
   {:from "B" :to "C" :relation :refines :confidence 1.0}
   {:from "C" :to "A" :relation :refines :confidence 1.0}
   {:from "D" :to "E" :relation :refines :confidence 1.0}
   {:from "E" :to "F" :relation :refines :confidence 1.0}
   {:from "F" :to "D" :relation :refines :confidence 1.0}
   {:from "C" :to "D" :relation :co-accessed :confidence 0.3}])

(def ^:private cases
  {:empty          {:edges []}
   :triangle       {:edges triangle}
   :two-triangles  {:edges two-triangles}
   :two-cluster    {:edges two-cluster}
   :two-cluster-hi {:edges two-cluster :resolution 3.0}})

;; ── connectivity helper (Leiden headline theorem) ────────────────────────────

(defn- adjacency [edges]
  (reduce (fn [m {:keys [from to]}]
            (-> m (update from (fnil conj #{}) to) (update to (fnil conj #{}) from)))
          {} edges))

(defn- community-connected? [adj members]
  (let [mset (set members)
        seen (loop [stack [(first members)] seen #{}]
               (if-let [x (peek stack)]
                 (if (seen x)
                   (recur (pop stack) seen)
                   (recur (into (pop stack) (filter mset (adj x))) (conj seen x)))
                 seen))]
    (= seen mset)))

(defn- all-communities-connected? [edges labels]
  (let [adj (adjacency edges)]
    (every? (fn [[_ members]] (community-connected? adj (map key members)))
            (group-by val labels))))

(defn- round6 [x] (/ (Math/round (* (double x) 1.0e6)) 1.0e6))

;; ── subject under contract ───────────────────────────────────────────────────

(defn run-leiden-contract
  "Pure contract projection of a Leiden run: community count, sorted sizes,
   rounded modularity, connectivity, and the Q ≥ Louvain − ε invariant."
  [{:keys [edges resolution]}]
  (let [opts (when resolution {:resolution resolution})
        res  (leiden/detect-communities edges weight-of opts)]
    (if (r/err? res)
      {:status :error :error (:error res)}
      (let [{:keys [labels modularity communities]} (:ok res)
            ge-louvain
            (if (empty? edges)
              true
              (let [g   (:ok (csr/build edges weight-of))
                    lou (kernel/run-louvain g (or resolution 1.0) 100 50)]
                (>= modularity (- (:modularity lou) 1.0e-9))))]
        {:status        :ok
         :communities   communities
         :sizes         (vec (sort (map (comp count val) (group-by val labels))))
         :modularity    (round6 modularity)
         :connected     (all-communities-connected? edges labels)
         :ge-louvain    ge-louvain}))))

(defn- contract-shape-ok?
  [out]
  (and (= :ok (:status out))
       (integer? (:communities out))
       (vector? (:sizes out))
       (number? (:modularity out))
       ;; the two Leiden invariants must ALWAYS hold
       (true? (:connected out))
       (true? (:ge-louvain out))))

(def ^:private gen-case (gen/elements (vals cases)))

(defn- assert-contract-cases
  []
  ;; empty graph → trivial partition
  (is (= {:status :ok :communities 0 :sizes [] :modularity 0.0
          :connected true :ge-louvain true}
         (run-leiden-contract (:empty cases))))
  ;; single triangle → one community of 3, Q = 0
  (is (= {:communities 1 :sizes [3] :modularity 0.0}
         (select-keys (run-leiden-contract (:triangle cases))
                      [:communities :sizes :modularity])))
  ;; two triangles + bridge → two communities of 3, Q = 0.357142…
  (is (= {:communities 2 :sizes [3 3] :modularity (round6 (/ 2.5 7.0))}
         (select-keys (run-leiden-contract (:two-triangles cases))
                      [:communities :sizes :modularity])))
  ;; two-cluster splits A.. and D.. apart, every community connected
  (let [out (run-leiden-contract (:two-cluster cases))]
    (is (= 2 (:communities out)))
    (is (true? (:connected out)))
    (is (true? (:ge-louvain out))))
  ;; higher resolution → at least as many communities
  (is (>= (:communities (run-leiden-contract (:two-cluster-hi cases)))
          (:communities (run-leiden-contract (:two-cluster cases))))))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta leiden-communities-contract
  hive-knowledge.graph-algos.algo.leiden-trifecta-test/run-leiden-contract
  {:golden-path "test/golden/graph-algos/leiden-communities.edn"
   :cases       cases
   :gen         gen-case
   :pred        contract-shape-ok?
   :property-type :pred
   :num-tests   100
   ;; NOTE: deftest-mutations rebinds the subject var via alter-var-root, so a
   ;; mutant MUST NOT call run-leiden-contract (that would recurse into itself).
   ;; Each mutant is a self-contained constant that violates ≥1 asserted fact.
   :mutations
   [["always-one-community"
     (fn [_] {:status :ok :communities 1 :sizes [99] :modularity 0.0
              :connected true :ge-louvain true})]
    ["break-connectivity"
     (fn [_] {:status :ok :communities 2 :sizes [3 3] :modularity 0.0
              :connected false :ge-louvain true})]
    ["inflate-modularity"
     (fn [_] {:status :ok :communities 2 :sizes [3 3] :modularity 999.0
              :connected true :ge-louvain true})]
    ["wrong-sizes"
     (fn [_] {:status :ok :communities 2 :sizes [1 5] :modularity 0.0
              :connected true :ge-louvain true})]]
   :assert assert-contract-cases})
