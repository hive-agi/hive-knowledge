;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(ns hive-knowledge.catchup.piggyback-rank-test
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-knowledge.catchup.piggyback :as pb]
            [hive-knowledge.catchup.piggyback-rank :as rank]
            [clojure.set :as set]
            [hive-schemas.test :as hst]))

(use-fixtures :each (fn [f] (pb/reset-all!) (f) (pb/reset-all!)))

(def ^:private blocks
  {:synthesis   "short brief about carto indexing"
   :kg-insights "edges and traversal counts"
   :context     (apply str "bulk index " (repeat 500 "decision-row "))})

(deftest select-never-wedges-on-an-oversized-block
  (testing "a single block larger than the budget is still delivered, alone"
    (let [{:keys [deliver defer]} (rank/select {:context (apply str (repeat 9000 "x"))}
                                               {:char-budget 100})]
      (is (= [:context] (keys deliver)))
      (is (empty? defer)))))

(deftest select-defers-the-bulk-block-under-budget
  (testing "small blocks ride together, the bulk block waits"
    (let [{:keys [deliver defer]} (rank/select blocks {:char-budget 4000})]
      (is (contains? deliver :synthesis))
      (is (contains? deliver :kg-insights))
      (is (= [:context] (keys defer)) "the large context block is deferred"))))

(deftest select-is-a-partition
  (testing "deliver and defer together are exactly the input, never lossy"
    (doseq [budget [1 50 4000 100000]]
      (let [{:keys [deliver defer]} (rank/select blocks {:char-budget budget})]
        (is (= blocks (merge deliver defer))
            (str "partition must be lossless at budget " budget))
        (is (empty? (set/intersection (set (keys deliver)) (set (keys defer))))
            "a block is never in both halves")))))

(deftest cues-outrank-category-bias
  (testing "a cue hit lifts the bulk block above an unmatched synthesis"
    (let [bs {:synthesis "nothing relevant here"
              :context   "traversal of the datahike konserve store"}
          ordered (rank/order bs #{"konserve"})]
      (is (= :context (ffirst ordered))
          "the cue-matching block leads even though :synthesis has the higher bias"))))

(deftest short-cues-are-ignored
  (testing "a two-char cue matches too much to carry signal"
    (is (= (rank/score :context "an arbitrary body" #{"a" "of"})
           (rank/score :context "an arbitrary body" #{}))
        "sub-threshold cues must not move the score")))

(deftest ordering-is-deterministic
  (testing "ties break on category name, not map iteration"
    (let [bs {:synthesis "x" :kg-insights "x" :context "x"}]
      (is (apply = (repeatedly 20 #(rank/order bs #{})))))))

(deftest drain-1-arity-is-unchanged
  (testing "the ctx-free drain is still one-shot over the whole buffer"
    (pb/enqueue! "solo" blocks)
    (is (= blocks (pb/drain! "solo")))
    (is (nil? (pb/drain! "solo")) "buffer is emptied")))

(deftest drain-nil-ctx-is-byte-identical-to-1-arity
  (testing "ctx nil must not change the returned map or the buffer"
    (pb/enqueue! "a" blocks)
    (pb/enqueue! "b" blocks)
    (is (= (pb/drain! "a") (pb/drain! "b" nil)))
    (is (nil? (pb/drain! "a")))
    (is (nil? (pb/drain! "b")))))

(deftest drain-with-ctx-defers-rather-than-drops
  (testing "what does not fit stays buffered and arrives on a later call"
    (pb/enqueue! "c" blocks)
    (let [calls (loop [acc [] n 0]
                  (if (> n 10)
                    acc
                    (if-let [got (pb/drain! "c" {:cues #{} :char-budget 4000})]
                      (recur (conj acc got) (inc n))
                      acc)))]
      (is (seq calls))
      (is (< 1 (count calls)) "the buffer is spread over more than one call")
      (is (= blocks (apply merge calls))
          "across calls the session receives every block exactly once")
      (is (nil? (pb/drain! "c" {:cues #{}})) "and then the buffer is empty"))))

(deftest drain-with-ctx-leads-with-the-cue-match
  (testing "the block matching this call's cues arrives first, however large"
    (pb/enqueue! "d" {:synthesis "unrelated prose"
                      :context   "the konserve store layout"})
    (let [taken (pb/drain! "d" {:cues #{"konserve"} :char-budget 20})]
      (is (= [:context] (keys taken))
          "a relevant block busting the budget is still delivered, never wedged"))))

(deftest an-unmatched-block-is-gated-not-delivered
  (testing "the lever that actually pays: no cue hit, no delivery this turn"
    (pb/enqueue! "g" {:context "decisions and conventions"})
    (is (nil? (pb/drain! "g" {:cues #{"konserve"}}))
        "nothing the session asked about, so nothing is paid for")
    (is (= [:context] (keys (pb/drain! "g" {:cues #{"conventions"}})))
        "and it arrives the moment a cue reaches it")))

;; =============================================================================
;; The policy knob — the lab's control arm
;; =============================================================================

(deftest unlimited-budget-restores-the-one-shot-drain
  (testing "the control arm must be byte-identical to the legacy behaviour"
    (pb/enqueue! "ctrl" blocks)
    (pb/enqueue! "legacy" blocks)
    (let [ctrl (binding [rank/*char-budget* :unlimited]
                 (pb/drain! "ctrl" {:cues #{"carto"}}))
          legacy (pb/drain! "legacy")]
      (is (= legacy ctrl) "an unlimited budget delivers the whole buffer at once")
      (is (nil? (binding [rank/*char-budget* :unlimited]
                  (pb/drain! "ctrl" {:cues #{}})))
          "and leaves nothing buffered"))))

(deftest an-explicit-budget-outranks-the-dynamic-one
  (testing "opts win over the ambient policy, so a caller can always pin it"
    (binding [rank/*char-budget* :unlimited]
      (let [{:keys [defer]} (rank/select blocks {:char-budget 20})]
        (is (seq defer) "the explicit budget still bites")))))

(deftest resolve-budget-precedence
  (is (= 99 (rank/resolve-budget 99)) "explicit wins")
  (is (= rank/default-char-budget (rank/resolve-budget nil))
      "unset env falls back to the default")
  (binding [rank/*char-budget* 42]
    (is (= 42 (rank/resolve-budget nil))))
  (binding [rank/*char-budget* :unlimited]
    (is (= Long/MAX_VALUE (rank/resolve-budget nil)))))

(deftest patience-releases-a-gated-block-after-enough-refusals
  (testing "the gate's counterweight: standardisation lands even unasked-for"
    (pb/enqueue! "p" {:synthesis "a brief about nothing the session mentions"})
    (dotimes [i 3]
      (is (nil? (pb/drain! "p" {:cues #{"konserve"}}))
          (str "offer " (inc i) " refused")))
    (is (= [:synthesis] (keys (pb/drain! "p" {:cues #{"konserve"}})))
        "synthesis patience is 3, so the fourth call delivers it uncued")))

(deftest the-bulk-blocks-never-ride-on-patience-alone
  (testing "the blocks that ARE the carrying cost stay cue-gated forever"
    (pb/enqueue! "q" {:context "bulk index of decision rows"
                      :kg-insights "edge counts by relation"})
    (dotimes [_ 20]
      (is (nil? (pb/drain! "q" {:cues #{"konserve"}}))
          "no timer ever hands back the saving the gate exists to make"))
    (is (= [:context] (keys (pb/drain! "q" {:cues #{"decision"}})))
        "and each still arrives the moment a cue reaches it")
    (is (= [:kg-insights] (keys (pb/drain! "q" {:cues #{"relation"}}))))))

(deftest offers-advance-only-for-what-was-deferred
  (let [{:keys [deliver defer offers]}
        (rank/select blocks {:cues #{"carto"} :offers {:kg-insights 4}})]
    (is (= [:synthesis] (keys deliver)) "only the cue match rides")
    (is (= (set (keys defer)) (set (keys offers)))
        "every deferred block has its counter advanced, and nothing else does")
    (is (= 5 (:kg-insights offers)) "an existing count is carried forward")
    (is (= 1 (:context offers)) "a first refusal starts at one")))

(deftest select-is-still-a-partition-with-patience-on
  (testing "a third limit must not let a block fall between the two halves"
    (doseq [offers [{} {:synthesis 9} {:kg-insights 9 :context 9}]]
      (let [{:keys [deliver defer]} (rank/select blocks {:cues #{"zzz"}
                                                         :offers offers})]
        (is (= blocks (merge deliver defer))
            (str "deliver + defer is the whole buffer, offers " offers))
        (is (empty? (set/intersection (set (keys deliver)) (set (keys defer))))
            "and the two halves never overlap")))))

(deftest a-cue-match-still-beats-waiting
  (testing "patience is a floor on delivery, never a reordering"
    (let [{:keys [deliver]} (rank/select blocks {:cues #{"traversal"}
                                                 :offers {:synthesis 99}
                                                 :char-budget 30})]
      (is (= [:kg-insights] (keys deliver))
          "the cue match leads even when another block has waited longer"))))

(deftest patience-is-overridable-and-merges-over-the-default
  (testing "a partial override says only what it changes"
    (is (= 3 (:synthesis (rank/resolve-patience nil))))
    (is (= 1 (:synthesis (rank/resolve-patience {:synthesis 1}))))
    (is (nil? (:kg-insights (rank/resolve-patience {:synthesis 1})))
        "a category the override is silent about keeps its default")
    (binding [rank/*patience* {:context 0}]
      (is (zero? (:context (rank/resolve-patience nil)))
          "and :context can be switched on deliberately, by someone who means it"))))

(deftest parse-patience-reads-the-env-spelling
  (is (= {:synthesis 1 :context nil}
         (rank/parse-patience "synthesis=1,context=none"))
      "an env var cannot carry a map, so it carries this")
  (is (= {:synthesis 4} (rank/parse-patience {:synthesis 4})))
  (is (= {:synthesis nil} (rank/parse-patience "synthesis=banana"))
      "an unparseable count is cue-match-only, not a silently kept default")
  (is (nil? (rank/parse-patience "")) "saying nothing overrides nothing"))

;; =============================================================================
;; Schema-driven facets, driven by the `m/=>` contracts in piggyback-rank
;; =============================================================================

(hst/deftrifecta-from-schema select-law
  hive-knowledge.catchup.piggyback-rank/select
  {:in          [:cat rank/BlocksMap rank/SelectOpts]
   :out         rank/SelectResult
   ;; a lossless partition; offers advance exactly for the deferred keys
   :rel         (fn [[bs opts] {:keys [deliver defer offers]}]
                  (and (= bs (merge deliver defer))
                       (empty? (set/intersection (set (keys deliver)) (set (keys defer))))
                       (= (set (keys defer)) (set (keys offers)))
                       (every? (fn [[k n]] (= n (inc (get (:offers opts) k 0)))) offers)))
   :golden-path "test/golden/catchup/piggyback-rank-select.edn"
   :num-tests   200})

(hst/deftrifecta-from-schema wire-size-law
  hive-knowledge.catchup.piggyback-rank/wire-size
  {:in          [:cat rank/Category [:string {:gen/max 40}]]
   :out         pos-int?
   ;; the body plus both delimiters around the upper-cased tag
   :rel         (fn [[k body] out]
                  (= out (+ (count body) 17 (* 2 (count (name k))))))
   :golden-path "test/golden/catchup/piggyback-rank-wire-size.edn"
   :num-tests   150})

(hst/deftrifecta-from-schema patient-law
  hive-knowledge.catchup.piggyback-rank/patient?
  {:in          [:cat rank/Category [:maybe [:int {:min 0 :max 6}]] rank/PatienceMap]
   :out         :boolean
   :rel         (fn [[k offers pm] out]
                  (= out (boolean (when-let [p (get pm k)] (>= (or offers 0) p)))))
   :num-tests   200})
