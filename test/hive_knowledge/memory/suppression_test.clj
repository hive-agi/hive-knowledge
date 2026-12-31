(ns hive-knowledge.memory.suppression-test
  "Suppression is a CORRECTNESS boundary, not a ranking tweak.

   The acceptance case: write A, supersede it with B, search. A and B are
   semantically adjacent by construction, so A is a direct vanilla vector hit.
   Before this patch A survived the whole pipeline — `stage-logic-rerank` is
   additive-only (it splices NEW logic ids into :tag-hits-map and never
   subtracts), so `not-superseded*` could only govern which new ids got
   promoted. It could not delete a seed. The bug therefore reproduced with
   logic-search ON as well as OFF, which is why both toggle states are pinned
   here."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.memory.kgmem :as kgmem]
            [hive-knowledge.memory.smart-search :as ss]
            [hive-knowledge.memory.suppression :as sup]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(def supersede-store
  "B supersedes A — A is the wrong entry, B is the correction."
  (kgmem/->in-mem
   {:meta  {"A" {:type :note :scope :global}
            "B" {:type :note :scope :global}}
    :tags  {"A" #{"sigsegv"} "B" #{"sigsegv"}}
    :edges [{:from "B" :to "A" :relation :supersedes}]}))

(def cycle-store
  "An LSP-inferred :contradicts edge — a NAMESPACE DEPENDENCY CYCLE, not a
   truth verdict. Its target is not a wrong memory and must stay searchable."
  (kgmem/->in-mem
   {:meta  {"N1" {:type :note} "N2" {:type :note}}
    :tags  {"N1" #{"cycle"} "N2" #{"cycle"}}
    :edges [{:from "N1" :to "N2" :relation :contradicts :source-type :inferred}]}))

(defn- vanilla [ids]
  (mapv (fn [id] {:id id :type "note" :tags ["sigsegv"] :distance 0.1
                  :title (str "entry " id)})
        ids))

(defn- enrich-with
  "Run the public enrichment pipeline against `store` with the logic-rerank
   toggle pinned to `logic?`. `logic-search-enabled?` and the stages are
   private — redef the resolved var, as the other smart-search tests do."
  [store logic? query results & [include-superseded?]]
  (binding [kgmem/*kgmem* store]
    (with-redefs-fn {#'ss/logic-search-enabled? (constantly logic?)}
      (fn []
        (ss/enrich-search query results 10 nil include-superseded?)))))

;; =============================================================================
;; Acceptance — the superseded entry is never returned
;; =============================================================================

(deftest superseded-entry-never-returned-logic-on
  (testing "vanilla vector hit on the superseded entry is dropped at the merge boundary"
    (let [out (enrich-with supersede-store true "sigsegv" (vanilla ["A" "B"]))]
      (is (= #{"B"} (set (map :id out)))))))

(deftest superseded-entry-never-returned-logic-off
  (testing "correctness does not ride the logic-search rerank switch"
    (let [out (enrich-with supersede-store false "sigsegv" (vanilla ["A" "B"]))]
      (is (= #{"B"} (set (map :id out)))))))

(deftest kg-expansion-does-not-resurrect-the-superseded
  (testing "A, reachable ONLY by walking B's :supersedes edge, is not re-admitted
            as a kg-result — expand-via-kg's allowlist keeps the edge (that is how
            the correction is found) and the exit filter drops the loser"
    (binding [kgmem/*kgmem* supersede-store]
      (with-redefs-fn {#'ss/logic-search-enabled?  (constantly false)
                       ;; Pin the KG expansion + preview fetch: in a unit-test JVM
                       ;; both resolve against a KG that isn't there, so without
                       ;; this the kg-only path is vacuously empty and proves nothing.
                       #'ss/kg-neighbors           (fn [id] (if (= "B" id) ["A"] []))
                       #'ss/fetch-entry-preview    (fn [id] {:id id :type "note"
                                                             :title (str "entry " id)
                                                             :source "enrichment"})}
        (fn []
          (let [out (ss/enrich-search "sigsegv" (vanilla ["B"]) 10)]
            (is (not (contains? (set (map :id out)) "A")))
            (is (contains? (set (map :id out)) "B"))))))))

(deftest include-superseded-opt-in-still-returns-history
  (testing "the audit path stays reachable via the per-call opt-in"
    (let [out (enrich-with supersede-store true "sigsegv" (vanilla ["A" "B"]) true)]
      (is (= #{"A" "B"} (set (map :id out)))))))

(deftest contradicts-cycle-edge-does-not-suppress
  (testing "an :inferred :contradicts edge is a ns-dependency-cycle record, not a
            truth verdict — its target must still be returned"
    (let [out (enrich-with cycle-store true "cycle" (vanilla ["N1" "N2"]))]
      (is (= #{"N1" "N2"} (set (map :id out)))))))

;; =============================================================================
;; Unit — the suppression primitive itself
;; =============================================================================

(deftest superseded-reads-the-incoming-edge
  (is (true?  (sup/superseded? supersede-store "A")))
  (testing "the correction is not the error — direction is load-bearing"
    (is (false? (sup/superseded? supersede-store "B")))))

(deftest suppressed-ids-is-batched-and-total
  (is (= #{"A"} (sup/suppressed-ids supersede-store ["A" "B" "unknown"])))
  (testing "include-superseded? disables the whole boundary"
    (is (= #{} (sup/suppressed-ids supersede-store ["A" "B"]
                                   {:include-superseded? true}))))
  (testing "never throws — a nil store with no KG on the classpath suppresses nothing"
    (is (= #{} (sup/suppressed-ids nil ["A" "B"])))))

(deftest inferred-contradicts-never-suppresses-even-under-strict
  (testing "strict-contradictions? is about truth reconciliation, and an
            LSP-inferred cycle edge is not a reconciliation"
    (is (false? (sup/contradicted? cycle-store "N2")))
    (is (= #{} (sup/suppressed-ids cycle-store ["N1" "N2"]
                                   {:strict-contradictions? true})))))

(deftest manual-contradicts-suppresses-only-under-strict
  (let [store (kgmem/->in-mem
               {:meta  {"X" {:type :note} "Y" {:type :note}}
                :edges [{:from "X" :to "Y" :relation :contradicts
                         :source-type :manual}]})]
    (is (true? (sup/contradicted? store "Y")))
    (testing "off by default — the 69 live :contradicts edges are unaudited"
      (is (= #{} (sup/suppressed-ids store ["Y"]))))
    (testing "opt-in drops it"
      (is (= #{"Y"} (sup/suppressed-ids store ["Y"]
                                        {:strict-contradictions? true}))))))
