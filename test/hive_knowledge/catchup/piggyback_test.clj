(ns hive-knowledge.catchup.piggyback-test
  "Tests for catchup piggyback buffer.

   Key regression: enqueue! must MERGE blocks (not replace) so that
   two-phase enrichment (fast KG blocks first, slow synthesis later)
   accumulates correctly when the first batch hasn't been drained yet.

   Session-scoped: keyed by caller-id only (no project dimension)."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-knowledge.catchup.piggyback :as pb]))

(use-fixtures :each
  (fn [f]
    (pb/reset-all!)
    (f)
    (pb/reset-all!)))

;; =============================================================================
;; Basic Enqueue + Drain
;; =============================================================================

(deftest enqueue-and-drain-basic-test
  (testing "enqueue blocks then drain returns them"
    (pb/enqueue! "coord-proj" {:synthesis "synth text"
                               :kg-insights "kg text"})
    (let [result (pb/drain! "coord-proj")]
      (is (some? result))
      (is (= "synth text" (:synthesis result)))
      (is (= "kg text" (:kg-insights result))))))

(deftest drain-clears-buffer-test
  (testing "drain is one-shot — second drain returns nil"
    (pb/enqueue! "coord-proj" {:synthesis "text"})
    (is (some? (pb/drain! "coord-proj")))
    (is (nil? (pb/drain! "coord-proj")))))

(deftest drain-empty-returns-nil-test
  (testing "drain on empty buffer returns nil"
    (is (nil? (pb/drain! "coord-proj")))))

;; =============================================================================
;; REGRESSION: Merge semantics (two-phase enqueue)
;; =============================================================================

(deftest enqueue-merges-not-replaces-test
  (testing "REGRESSION: second enqueue! merges into existing blocks, not replaces"
    ;; Phase 1: fast KG blocks arrive
    (pb/enqueue! "coord-proj" {:kg-insights "kg data"
                               :context "context data"})
    ;; Phase 2: slow synthesis arrives later (before drain)
    (pb/enqueue! "coord-proj" {:synthesis "synth data"})

    ;; Drain should have ALL three blocks
    (let [result (pb/drain! "coord-proj")]
      (is (some? result) "drain should return blocks")
      (is (= "kg data" (:kg-insights result))
          "kg-insights from phase 1 preserved")
      (is (= "context data" (:context result))
          "context from phase 1 preserved")
      (is (= "synth data" (:synthesis result))
          "synthesis from phase 2 merged in"))))

(deftest enqueue-merge-overwrites-same-key-test
  (testing "merging the same key overwrites with latest value"
    (pb/enqueue! "coord-proj" {:kg-insights "v1"})
    (pb/enqueue! "coord-proj" {:kg-insights "v2"})
    (let [result (pb/drain! "coord-proj")]
      (is (= "v2" (:kg-insights result))
          "latest value wins for same key"))))

(deftest partial-drain-between-phases-test
  (testing "if drain happens between phase 1 and phase 2, both are delivered separately"
    ;; Phase 1 enqueue
    (pb/enqueue! "coord-proj" {:kg-insights "kg data"
                               :context "ctx data"})
    ;; Drain phase 1
    (let [r1 (pb/drain! "coord-proj")]
      (is (= "kg data" (:kg-insights r1)))
      (is (= "ctx data" (:context r1)))
      (is (nil? (:synthesis r1)) "synthesis not yet available"))

    ;; Phase 2 enqueue (after drain)
    (pb/enqueue! "coord-proj" {:synthesis "synth data"})
    ;; Drain phase 2
    (let [r2 (pb/drain! "coord-proj")]
      (is (= "synth data" (:synthesis r2))
          "synthesis delivered on second drain"))))

;; =============================================================================
;; TTL Expiry
;; =============================================================================

(deftest expired-buffer-returns-nil-test
  (testing "buffers older than TTL are discarded on drain"
    ;; Directly inject an expired entry (key is now just the caller-id-key string)
    (swap! pb/buffers assoc "coord-proj"
           {:blocks {:synthesis "old data"}
            :enqueued-at (- (System/currentTimeMillis) 700000)}) ; 11+ min ago
    (is (nil? (pb/drain! "coord-proj"))
        "expired buffer should be discarded")))

(deftrifecta sweep-and-enqueue-law
  hive-knowledge.catchup.piggyback/sweep-and-enqueue
  {:golden-path "test/golden/catchup/piggyback-sweep.edn"
   :apply? true
   :cases {:abandoned [{"abandoned" {:blocks {:context "old"} :enqueued-at 0}} "new" {:synthesis "fresh"} 700001]
           :boundary [{"still-live" {:blocks {:context "old"} :enqueued-at 100001}} "new" {:synthesis "fresh"} 700001]
           :merge [{"new" {:blocks {:context "first"} :enqueued-at 700000}} "new" {:synthesis "second"} 700001]
           :no-other [{"live" {:blocks {:context "kept"} :enqueued-at 700000}} "new" {:synthesis "fresh"} 700001]}
   :gen (gen/tuple (gen/return {}) (gen/return "new")
                   (gen/return {:synthesis "fresh"}) (gen/choose 700001 800000))
   :pred (fn [out] (and (map? out) (contains? out "new")
                        (= "fresh" (get-in out ["new" :blocks :synthesis]))))
   :num-tests 40
   :mutations [["never-sweeps" (fn [entries key blocks now]
                                   (assoc entries key {:blocks blocks :enqueued-at now}))]
               ["drops-new" (fn [entries _ _ _] entries)]]})

;; =============================================================================
;; Identity Isolation
;; =============================================================================

(deftest different-callers-isolated-test
  (testing "blocks from different callers don't interfere"
    (pb/enqueue! "coord-A" {:synthesis "A-synth"})
    (pb/enqueue! "coord-B" {:synthesis "B-synth"})

    (let [ra (pb/drain! "coord-A")
          rb (pb/drain! "coord-B")]
      (is (= "A-synth" (:synthesis ra)))
      (is (= "B-synth" (:synthesis rb))))))
