(ns hive-knowledge.multi-compact-integration-test
  "Integration tests for compact response compression through the multi-tool pipeline.

   Tests the FULL compact path end-to-end:
   handle-multi/handle-batch -> resolve-compress-mode -> run-multi
   -> format-results(:compact) -> format-results-compact -> abbreviated output.

   Covers:
   1. Batch + compact: true via handle-multi (abbreviated keys)
   2. Batch + compact string modes ('compact', 'minimal')
   3. Auto-detect via _caller_id 'swarm-*' / 'ling-*'
   4. Explicit opt-out compact: false overrides auto-detect
   5. Compact + dry_run shape (:dr, :p)
   6. Compact + validation failure (:E errors)
   7. Compact + mixed success/failure per-op results
   8. Direct tools/multi.clj handle-batch path
   9. Compact output structure invariants (flat :r, wave ordering)
  10. No-compact baseline comparison (verbose keys)"
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.data.json :as json]
            [hive-mcp.tools.multi :as multi]
            [hive-mcp.tools.consolidated.multi :as c-multi]))

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- parse-json-response
  "Parse a JSON MCP response. Returns parsed map or nil."
  [result]
  (when (and result (not (:isError result)) (:text result))
    (try
      (json/read-str (:text result) :key-fn keyword)
      (catch Exception _ nil))))

;; =============================================================================
;; Part 1: Batch + compact: true via handle-multi
;; =============================================================================

(deftest compact-batch-via-handle-multi-test
  (testing "handle-multi with compact: true produces abbreviated output"
    (let [result (c-multi/handle-multi
                  {"operations" [{"id" "op-1" "tool" "config" "command" "help"}
                                 {"id" "op-2" "tool" "preset" "command" "help"}]
                   "compact" true})
          parsed (parse-json-response result)]
      (is (some? parsed) "Should produce parseable JSON")
      ;; Abbreviated keys present
      (is (true? (:ok parsed)) "Should have :ok (abbreviated :success)")
      (is (map? (:s parsed)) "Should have :s (abbreviated :summary)")
      (is (vector? (:r parsed)) "Should have :r (flattened wave results)")
      ;; Abbreviated summary keys
      (is (= 2 (:t (:s parsed))) ":t (total) should be 2")
      (is (= 2 (:ok (:s parsed))) ":ok (success count) should be 2")
      (is (= 0 (:f (:s parsed))) ":f (failed) should be 0")
      (is (= 1 (:w (:s parsed))) ":w (waves) should be 1")
      ;; Verbose keys should NOT appear
      (is (nil? (:success parsed)) "Original :success key should be absent")
      (is (nil? (:summary parsed)) "Original :summary key should be absent")
      (is (nil? (:waves parsed)) "Original :waves key should be absent"))))

(deftest compact-batch-op-results-shape-test
  (testing "Compact batch op results have abbreviated shape"
    (let [result (c-multi/handle-multi
                  {"operations" [{"id" "cfg" "tool" "config" "command" "help"}]
                   "compact" true})
          parsed (parse-json-response result)
          ops (:r parsed)]
      (is (= 1 (count ops)))
      (let [op (first ops)]
        (is (= "cfg" (:id op)) "Op result should have :id")
        (is (true? (:ok op)) "Op result should have :ok (abbreviated :success)")
        (is (some? (:d op)) "Op result should have :d (abbreviated :result)")
        ;; Verbose op keys should NOT appear
        (is (nil? (:success op)) "Original :success should be absent from op")
        (is (nil? (:result op)) "Original :result should be absent from op")))))

;; =============================================================================
;; Part 2: String compact modes
;; =============================================================================

(deftest compact-string-mode-compact-test
  (testing "compact: 'compact' string mode produces abbreviated output"
    (let [result (c-multi/handle-multi
                  {"operations" [{"id" "op-1" "tool" "config" "command" "help"}]
                   "compact" "compact"})
          parsed (parse-json-response result)]
      (is (some? parsed))
      (is (true? (:ok parsed)))
      (is (map? (:s parsed)))
      (is (vector? (:r parsed))))))

(deftest compact-string-mode-minimal-test
  (testing "compact: 'minimal' string mode resolves through pipeline"
    ;; Note: without L3+ extensions, minimal mode falls through to
    ;; format-results-compact (same as :compact) because compress/format-results-compact
    ;; is called for any truthy compact mode
    (let [result (c-multi/handle-multi
                  {"operations" [{"id" "op-1" "tool" "config" "command" "help"}]
                   "compact" "minimal"})
          parsed (parse-json-response result)]
      (is (some? parsed))
      ;; Minimal mode resolves as :minimal which is truthy -> compact formatting applied
      (is (true? (:ok parsed)))
      (is (map? (:s parsed))))))

;; =============================================================================
;; Part 3: Auto-detect via _caller_id
;; =============================================================================

(deftest compact-auto-detect-swarm-caller-test
  (testing "_caller_id 'swarm-*' auto-detects compact mode"
    (let [result (c-multi/handle-multi
                  {"operations" [{"id" "op-1" "tool" "config" "command" "help"}
                                 {"id" "op-2" "tool" "preset" "command" "help"}]
                   "_caller_id" "swarm-worker-1770255229"})
          parsed (parse-json-response result)]
      (is (some? parsed))
      ;; Auto-detect should trigger compact output
      (is (true? (:ok parsed)) "Auto-detected compact should produce :ok")
      (is (map? (:s parsed)) "Auto-detected compact should produce :s")
      (is (vector? (:r parsed)) "Auto-detected compact should produce :r")
      (is (nil? (:success parsed)) "Verbose :success should be absent"))))

(deftest compact-auto-detect-ling-caller-test
  (testing "_caller_id 'ling-*' auto-detects compact mode"
    (let [result (c-multi/handle-multi
                  {"operations" [{"id" "op-1" "tool" "config" "command" "help"}]
                   "_caller_id" "ling-worker-42"})
          parsed (parse-json-response result)]
      (is (some? parsed))
      (is (true? (:ok parsed)))
      (is (map? (:s parsed)))
      (is (vector? (:r parsed))))))

(deftest compact-no-auto-detect-coordinator-test
  (testing "_caller_id 'coordinator' does NOT trigger compact"
    (let [result (c-multi/handle-multi
                  {"operations" [{"id" "op-1" "tool" "config" "command" "help"}]
                   "_caller_id" "coordinator"})
          parsed (parse-json-response result)]
      (is (some? parsed))
      ;; Coordinator should get verbose output
      (is (some? (:success parsed)) "Coordinator should get verbose :success")
      (is (some? (:summary parsed)) "Coordinator should get verbose :summary")
      (is (some? (:waves parsed)) "Coordinator should get verbose :waves")
      (is (nil? (:ok parsed)) "Coordinator should NOT get abbreviated :ok")
      (is (nil? (:s parsed)) "Coordinator should NOT get abbreviated :s"))))

;; =============================================================================
;; Part 4: Explicit opt-out overrides auto-detect
;; =============================================================================

(deftest compact-false-overrides-auto-detect-test
  (testing "compact: false with ling _caller_id produces verbose output"
    (let [result (c-multi/handle-multi
                  {"operations" [{"id" "op-1" "tool" "config" "command" "help"}]
                   "_caller_id" "swarm-worker-123"
                   "compact" false})
          parsed (parse-json-response result)]
      (is (some? parsed))
      ;; Explicit false should override auto-detect -> verbose output
      (is (some? (:success parsed)) "Opt-out should produce verbose :success")
      (is (some? (:summary parsed)) "Opt-out should produce verbose :summary")
      (is (nil? (:ok parsed)) "Opt-out should NOT produce abbreviated :ok")
      (is (nil? (:s parsed)) "Opt-out should NOT produce abbreviated :s"))))

;; =============================================================================
;; Part 5: Compact + dry_run
;; =============================================================================

(deftest compact-dry-run-test
  (testing "compact: true + dry_run: true produces compact dry-run shape"
    (let [result (c-multi/handle-multi
                  {"operations" [{"id" "a" "tool" "config" "command" "help"}
                                 {"id" "b" "tool" "preset" "command" "help"
                                  "depends_on" ["a"]}]
                   "compact" true
                   "dry_run" true})
          parsed (parse-json-response result)]
      (is (some? parsed))
      (is (true? (:ok parsed)) "Compact dry-run should have :ok")
      (is (true? (:dr parsed)) "Compact dry-run should have :dr true")
      (is (some? (:p parsed)) "Compact dry-run should have :p (plan)")
      (is (nil? (:r parsed)) "Compact dry-run should NOT have :r (no execution)")
      (is (map? (:s parsed)) "Compact dry-run should have :s (summary)"))))

;; =============================================================================
;; Part 6: Compact + validation failure
;; =============================================================================

(deftest compact-validation-failure-test
  (testing "compact: true with invalid ops produces compact error shape"
    (let [result (c-multi/handle-multi
                  {"operations" [{"id" "no-tool" "command" "help"}]
                   "compact" true})
          parsed (parse-json-response result)]
      (is (some? parsed))
      (is (false? (:ok parsed)) "Compact error should have :ok false")
      (is (seq (:E parsed)) "Compact error should have :E (errors vector)")
      ;; :r is present but empty (waves={} is truthy, flattens to [])
      (is (empty? (:r parsed)) "Compact error should have empty :r"))))

;; =============================================================================
;; Part 7: Compact + mixed success/failure
;; =============================================================================

(deftest compact-mixed-success-failure-test
  (testing "compact: true with mixed results shows per-op :ok/:e"
    (let [result (c-multi/handle-multi
                  {"operations" [{"id" "good" "tool" "config" "command" "help"}
                                 {"id" "bad" "tool" "nonexistent-xyz" "command" "noop"}]
                   "compact" true})
          parsed (parse-json-response result)]
      (is (some? parsed))
      (is (false? (:ok parsed)) "Mixed results should have :ok false")
      (is (= 2 (count (:r parsed))) "Should have 2 op results")
      ;; Check per-op results
      (let [by-id (into {} (map (juxt :id identity) (:r parsed)))]
        (is (true? (:ok (get by-id "good"))) "Good op should have :ok true")
        (is (some? (:d (get by-id "good"))) "Good op should have :d (result data)")
        (is (false? (:ok (get by-id "bad"))) "Bad op should have :ok false")
        (is (some? (:e (get by-id "bad"))) "Bad op should have :e (error message)"))
      ;; Summary should reflect mixed results
      (is (= 1 (:ok (:s parsed))) "Summary :ok (success count) should be 1")
      (is (= 1 (:f (:s parsed))) "Summary :f (failed) should be 1"))))

;; =============================================================================
;; Part 8: Direct tools/multi.clj handle-batch path
;; =============================================================================

(deftest compact-direct-handle-batch-test
  (testing "tools/multi.clj handle-batch with :compact true"
    (let [result (multi/handle-batch
                  {:operations [{"id" "op-1" "tool" "config" "command" "help"}
                                {"id" "op-2" "tool" "preset" "command" "help"}]
                   :compact true})
          parsed (parse-json-response result)]
      (is (some? parsed))
      (is (true? (:ok parsed)) "Direct handle-batch compact should work")
      (is (map? (:s parsed)))
      (is (vector? (:r parsed)))
      (is (= 2 (:t (:s parsed)))))))

(deftest compact-direct-handle-batch-auto-detect-test
  (testing "tools/multi.clj handle-batch with _caller_id auto-detect"
    (let [result (multi/handle-batch
                  {:operations [{"id" "op-1" "tool" "config" "command" "help"}]
                   :_caller_id "swarm-impl-autocompact-1770860775"})
          parsed (parse-json-response result)]
      (is (some? parsed))
      (is (true? (:ok parsed)) "Direct handle-batch auto-detect should produce compact")
      (is (map? (:s parsed))))))

;; =============================================================================
;; Part 9: Compact output structure invariants
;; =============================================================================

(deftest compact-flattens-waves-test
  (testing "Compact :r is a flat vector (waves flattened, not nested)"
    (let [result (c-multi/handle-multi
                  {"operations" [{"id" "a" "tool" "config" "command" "help"}
                                 {"id" "b" "tool" "preset" "command" "help"
                                  "depends_on" ["a"]}
                                 {"id" "c" "tool" "kg" "command" "stats"
                                  "depends_on" ["b"]}]
                   "compact" true})
          parsed (parse-json-response result)]
      (is (some? parsed))
      ;; :r should be a flat vector of op results, not wave-grouped
      (is (vector? (:r parsed)))
      (is (= 3 (count (:r parsed))))
      ;; Each element should be a map with :id and :ok
      (doseq [op (:r parsed)]
        (is (string? (:id op)) "Each op in :r should have string :id")
        (is (boolean? (:ok op)) "Each op in :r should have boolean :ok")))))

(deftest compact-preserves-op-ids-test
  (testing "Compact preserves all operation IDs in results"
    (let [result (c-multi/handle-multi
                  {"operations" [{"id" "alpha" "tool" "config" "command" "help"}
                                 {"id" "beta" "tool" "preset" "command" "help"}
                                 {"id" "gamma" "tool" "kg" "command" "stats"}]
                   "compact" true})
          parsed (parse-json-response result)
          result-ids (set (map :id (:r parsed)))]
      (is (= #{"alpha" "beta" "gamma"} result-ids)))))

;; =============================================================================
;; Part 10: No-compact baseline (verbose output)
;; =============================================================================

(deftest no-compact-baseline-verbose-test
  (testing "Without compact, output uses verbose keys"
    (let [result (c-multi/handle-multi
                  {"operations" [{"id" "op-1" "tool" "config" "command" "help"}
                                 {"id" "op-2" "tool" "preset" "command" "help"}]})
          parsed (parse-json-response result)]
      (is (some? parsed))
      ;; Verbose keys present
      (is (true? (:success parsed)) "Should have verbose :success")
      (is (map? (:summary parsed)) "Should have verbose :summary")
      (is (map? (:waves parsed)) "Should have verbose :waves")
      ;; Verbose summary keys
      (is (= 2 (:total (:summary parsed))))
      (is (= 2 (:success (:summary parsed))))
      (is (= 0 (:failed (:summary parsed))))
      ;; Abbreviated keys should NOT appear
      (is (nil? (:ok parsed)) "Abbreviated :ok should be absent")
      (is (nil? (:s parsed)) "Abbreviated :s should be absent")
      (is (nil? (:r parsed)) "Abbreviated :r should be absent"))))

(deftest no-compact-vs-compact-same-data-test
  (testing "Compact and verbose produce same logical data, different shape"
    (let [ops [{"id" "op-1" "tool" "config" "command" "help"}
               {"id" "op-2" "tool" "preset" "command" "help"}]
          verbose (parse-json-response
                   (c-multi/handle-multi {"operations" ops}))
          compact (parse-json-response
                   (c-multi/handle-multi {"operations" ops "compact" true}))]
      ;; Same success status
      (is (= (:success verbose) (:ok compact)))
      ;; Same total count
      (is (= (:total (:summary verbose)) (:t (:s compact))))
      ;; Same success count
      (is (= (:success (:summary verbose)) (:ok (:s compact))))
      ;; Same number of op results
      (let [verbose-ops (mapcat val (:waves verbose))
            compact-ops (:r compact)]
        (is (= (count verbose-ops) (count compact-ops)))))))

(comment
  ;; Run all tests in this namespace via REPL
  (require '[clojure.test :refer [run-tests]])
  (run-tests 'hive-mcp.tools.multi-compact-integration-test))
