(ns hive-knowledge.catchup.enrichment-test
  "Tests for catchup enrichment two-phase enqueue behavior.

   Key regression: fast KG blocks must be enqueued BEFORE the slow
   LLM synthesis completes, so they're available on the very next
   tool call (~1-2s after catchup). Without this, all blocks waited
   for synthesis (~15s) and the user never saw them."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-knowledge.catchup.piggyback :as pb]
            [hive-schemas.test :as hst]
            [hive-knowledge.catchup.enrichment :as enrichment]
            [hive-test.golden :refer [deftest-golden]]))

(use-fixtures :each
  (fn [f]
    (pb/reset-all!)
    (f)
    (pb/reset-all!)))

;; =============================================================================
;; Two-Phase Enrichment Simulation
;; =============================================================================
;; We can't easily call catchup-enrich* directly (it requires Chroma/KG infra),
;; but we can simulate the exact enqueue pattern the fix produces and verify
;; the buffer behavior matches expectations.

(deftest two-phase-enqueue-simulates-enrichment-test
  (testing "REGRESSION: simulates the two-phase enqueue pattern from catchup-enrich*"
    (let [agent-id "coordinator:12345-hive"
          ;; Simulate: phase 1 fast blocks enqueued immediately
          fast-blocks {:kg-insights "{:edge-count 42}"
                       :context "{:decisions [...] :conventions [...]}"}
          ;; Simulate: phase 2 synthesis arrives 10+ seconds later
          synthesis-block {:synthesis "{:synthesis \"Active fronts...\"}"}

          ;; Track drain results across multiple tool calls
          drains (atom [])]

      ;; Phase 1: fast blocks land
      (pb/enqueue! agent-id fast-blocks)

      ;; Tool call 1 (happens ~2s after catchup): drains fast blocks
      (swap! drains conj (pb/drain! agent-id))

      ;; Phase 2: synthesis arrives (would be ~15s after catchup)
      (pb/enqueue! agent-id synthesis-block)

      ;; Tool call 2: drains synthesis
      (swap! drains conj (pb/drain! agent-id))

      ;; Verify: tool call 1 got KG + context (fast blocks)
      (let [d1 (first @drains)]
        (is (some? d1) "first drain should return fast blocks")
        (is (some? (:kg-insights d1)) "kg-insights available on first drain")
        (is (some? (:context d1)) "context available on first drain")
        (is (nil? (:synthesis d1)) "synthesis NOT yet available on first drain"))

      ;; Verify: tool call 2 got synthesis
      (let [d2 (second @drains)]
        (is (some? d2) "second drain should return synthesis")
        (is (some? (:synthesis d2)) "synthesis available on second drain")))))

(deftest two-phase-both-arrive-before-drain-test
  (testing "when both phases complete before any drain, all blocks delivered together"
    (let [agent-id "coordinator:99999-hive"]
      ;; Both phases complete before user makes next tool call
      (pb/enqueue! agent-id {:kg-insights "kg" :context "ctx"})
      (pb/enqueue! agent-id {:synthesis "synth"})

      ;; Single drain gets everything
      (let [result (pb/drain! agent-id)]
        (is (= "kg" (:kg-insights result)))
        (is (= "ctx" (:context result)))
        (is (= "synth" (:synthesis result))
            "all three blocks in single drain")))))

(deftest old-behavior-regression-test
  (testing "REGRESSION: old behavior (assoc) would lose phase-1 blocks when phase-2 enqueues"
    ;; This test would FAIL with the old `assoc` implementation:
    ;; (swap! buffers assoc buffer-key {:blocks blocks-map ...})
    ;; because phase 2 would overwrite phase 1's blocks entirely.
    (let [agent-id "coordinator:test-hive"]
      ;; Phase 1: enqueue 2 blocks
      (pb/enqueue! agent-id {:kg-insights "important-kg"
                                        :context "important-ctx"})
      ;; Phase 2: enqueue 1 block (must NOT erase phase 1)
      (pb/enqueue! agent-id {:synthesis "synth"})

      ;; Drain: all 3 blocks must be present
      (let [result (pb/drain! agent-id)]
        (is (= 3 (count result)) "exactly 3 blocks")
        (is (= "important-kg" (:kg-insights result))
            "REGRESSION: kg-insights from phase 1 must survive phase 2 enqueue")
        (is (= "important-ctx" (:context result))
            "REGRESSION: context from phase 1 must survive phase 2 enqueue")
        (is (= "synth" (:synthesis result))
            "synthesis from phase 2 present")))))

;; =============================================================================
;; Schema-driven facets over the `m/=>` contracts of catchup.enrichment
;; =============================================================================

(def ^:private RowIn
  [:map
   [:id [:enum "d1" "d2"]]
   [:T [:enum "decision" "convention"]]
   [:P [:enum "one" "two"]]
   [:noise {:optional true} :int]
   [:kg {:optional true}
    [:or [:map-of {:gen/max 2} [:enum :supersedes :depends-on] [:vector {:gen/max 3} :string]]
     [:enum "opaque"]]]])

(hst/deftrifecta-from-schema context-row-law
  hive-knowledge.catchup.enrichment/context-row
  {:in          RowIn
   :out         enrichment/ContextRow
   ;; id/T/P kept, other keys dropped; a map :kg becomes counts, others pass
   :rel         (fn [e out]
                  (and (= (select-keys e [:id :T :P]) (dissoc out :kg))
                       (let [kg (:kg e)]
                         (cond
                           (map? kg) (= (not-empty (update-vals kg count)) (:kg out))
                           (some? kg) (= kg (:kg out))
                           :else (not (contains? out :kg))))))
   :golden-path "test/golden/catchup/enrichment-context-row.edn"
   :num-tests   150})

(deftest-golden synthesis-block-golden
  "test/golden/catchup/enrichment-synthesis-block.edn"
  ;; the synthesize-fn seam: a skip yields nil, a result passes through,
  ;; and the fn sees only the scope-gated raw entries
  (let [seen (atom nil)
        sfn  (fn [st] (reset! seen st) {:synthesis "brief" :model "m"})]
    {:skipped (enrichment/synthesis-block {:synthesize-fn (fn [_] {:skipped true})}
                                          {:project-id nil})
     :ok      (enrichment/synthesis-block {:synthesize-fn sfn}
                                          {:project-id nil
                                           :decisions-raw [{:id "d1" :tags []}]})
     :seen    @seen}))
