;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(ns hive-knowledge.catchup.piggyback-econ-test
  "What the drain policy is WORTH, computed rather than asserted.

   A block injected into a transcript is not paid once: it is re-sent on every
   later API call of the session, so its true cost is `chars x turns-remaining`
   (principle 20260727233018-067f33a2). That makes the delivery SCHEDULE, not
   the volume, the thing a policy controls, and it is why a budgeted drain can
   be strictly cheaper while delivering the identical bytes.

   This namespace measures that difference on the block sizes actually
   observed on a live coordinator, and fails if the budgeted policy is ever
   not cheaper. It is a measurement with an assertion attached, so the number
   cannot rot into a claim nobody re-checks."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.catchup.piggyback :as pb]
            [hive-knowledge.catchup.piggyback-rank :as rank]
            [hive-knowledge.catchup.enrichment :as enrich]))

(def observed
  "Enrichment block sizes measured on the live coordinator, 2026-09-15, from a
   single `memory search` whose own answer was 3,502 chars."
  {:context     6800
   :kg-insights 1900
   :synthesis   1200})

(defn- body-of
  "A filler body of `n` chars carrying `cue` when asked, so ordering is
   exercised by the same path production uses."
  [n cue]
  (str cue (apply str (repeat (max 0 (- n (count cue))) "x"))))

(defn- buffer-for [cues-in]
  (reduce-kv (fn [m k n] (assoc m k (body-of n (get cues-in k ""))))
             {} observed))

(defn- carrying-cost
  "Total chars READ across a session of `turns` calls, given a schedule of
   `[turn chars]` deliveries. A block delivered on turn t is re-read on every
   turn from t to `turns` inclusive."
  [turns schedule]
  (reduce (fn [acc [t chars]] (+ acc (* chars (inc (- turns t))))) 0 schedule))

(defn- legacy-schedule
  "One-shot: the whole buffer lands on the first call."
  [buffer]
  [[1 (reduce + (map count (vals buffer)))]])

(defn- budgeted-schedule
  "Drain the buffer one call at a time under the budgeted policy, recording
   which turn each delivery landed on. `cue-stream` gives the cues harvested
   from each successive tool call. Uses the REAL drain, not a model of it."
  [buffer turns cue-stream]
  (pb/reset-all!)
  (pb/enqueue! "econ" buffer)
  (vec
   (for [t (range 1 (inc turns))
         :let [got (pb/drain! "econ" {:cues (nth cue-stream (dec t) #{})})]
         :when (seq got)]
     [t (reduce + (map count (vals got)))])))

(deftest the-budgeted-drain-delivers-the-same-bytes
  (testing "cheaper must not mean lossy: with no cues to gate on, all bytes arrive"
    (let [buffer (buffer-for {})
          sched (budgeted-schedule buffer 10 (repeat #{}))
          delivered (reduce + (map second sched))]
      (is (= (reduce + (map count (vals buffer))) delivered)
          "every byte still arrives, only later"))))

(deftest spreading-alone-is-a-weak-lever
  (testing "the budget without the gate saves a flat one-turn carry, and that is all"
    (doseq [turns [10 20 40]]
      (let [buffer (buffer-for {})
            legacy (carrying-cost turns (legacy-schedule buffer))
            budgeted (carrying-cost turns (budgeted-schedule buffer turns (repeat #{})))]
        (println (format "budget only: turns=%-3d legacy=%-9d budgeted=%-9d saved=%-8d (%.1f%%)"
                         turns legacy budgeted (- legacy budgeted)
                         (* 100.0 (/ (double (- legacy budgeted)) legacy))))
        (is (< budgeted legacy))
        (is (< (/ (double (- legacy budgeted)) legacy) 0.10)
            "and the saving is small, which is WHY the cue gate exists")))))

(deftest relevance-ordering-front-loads-what-the-call-is-about
  (testing "the block this call is about arrives first, not the biggest one"
    (let [buffer (buffer-for {:context "konserve"})
          sched (budgeted-schedule buffer 10 (repeat #{"konserve"}))]
      (is (= 1 (ffirst sched)))
      (is (>= (second (first sched)) (:context observed))
          "the cue-matching block leads even though it is the bulk block"))))

(def coding-cues
  "Cues a real coding session harvests: file names, tool verbs, symbols. None
   of them is about the decisions and conventions the CONTEXT block carries."
  (repeat #{"carto" "write-form" "namespace" "deps" "test"}))

(def ^:private no-patience-at-all
  "Every category cue-gated only. This is the gate's CEILING and the control
   arm for pricing patience: whatever the shipped policy costs above this, it
   is buying the guarantee that a block the session never cues still lands."
  {:synthesis nil :kg-insights nil :context nil})

(deftest an-irrelevant-buffer-is-never-paid-for
  (testing "the gate in isolation: enrichment nothing asked about costs nothing"
    (let [buffer (buffer-for {})
          turns 40
          legacy (carrying-cost turns (legacy-schedule buffer))
          gated (carrying-cost turns
                               (binding [rank/*patience* no-patience-at-all]
                                 (budgeted-schedule buffer turns coding-cues)))]
      (println (format "irrelevant buffer, %d turns: legacy=%d gated=%d saved=%.1f%%"
                       turns legacy gated
                       (* 100.0 (/ (double (- legacy gated)) legacy))))
      (is (zero? gated)
          "a buffer no cue ever reaches is never delivered, so it is never paid for")
      (is (pos? legacy))
      (is (pos? (carrying-cost turns (budgeted-schedule buffer turns coding-cues)))
          "the SHIPPED policy is not this, because a total gate can starve the brief - what it costs instead is priced in patience-is-priced-not-assumed"))))

(deftest a-block-arrives-the-moment-the-session-turns-to-it
  (testing "gating defers, it does not discard"
    (let [buffer (buffer-for {:context "konserve"})
          turns 10
          bulk? (fn [[_ chars]] (>= chars (:context observed)))
          ;; the session asks about konserve on turn 5 and not before
          stream (concat (repeat 4 #{"carto" "namespace"})
                         [#{"konserve"}]
                         (repeat 5 #{"carto"}))
          sched (budgeted-schedule buffer turns stream)
          legacy (carrying-cost turns (legacy-schedule buffer))
          gated (carrying-cost turns sched)]
      (println (format "late-relevance, %d turns: legacy=%d gated=%d saved=%.1f%%  schedule=%s"
                       turns legacy gated
                       (* 100.0 (/ (double (- legacy gated)) legacy))
                       (pr-str sched)))
      (is (= [5] (map first (filter bulk? sched)))
          "the bulk block lands on the turn the cue first hits, and only then")
      (is (< gated legacy)))))

(deftest patience-is-priced-not-assumed
  (testing "what the anti-starvation guarantee costs, measured before it ships"
    (let [buffer (buffer-for {})
          turns 40
          legacy (carrying-cost turns (legacy-schedule buffer))
          cost (fn [p] (carrying-cost turns
                                      (binding [rank/*patience* p]
                                        (budgeted-schedule buffer turns coding-cues))))
          ceiling (cost no-patience-at-all)
          shipped (carrying-cost turns (budgeted-schedule buffer turns coding-cues))]
      (doseq [p [no-patience-at-all
                 {:synthesis 3 :kg-insights nil :context nil}
                 {:synthesis 3 :kg-insights 20 :context nil}
                 {:synthesis 3 :kg-insights 20 :context 30}
                 {:synthesis 0 :kg-insights 0 :context 0}]]
        (let [c (cost p)]
          (println (format "patience %-46s cost=%-8d saved=%.1f%%"
                           (pr-str p) c
                           (* 100.0 (/ (double (- legacy c)) legacy))))))
      (is (zero? ceiling)
          "a total gate is free, and that is exactly why it is not the policy")
      (is (pos? shipped)
          "the shipped policy DOES pay - a guarantee that costs nothing was not a guarantee")
      (is (< (/ (double shipped) legacy) 0.15)
          "and it buys the brief's delivery for under 15% of the one-shot cost")
      (is (< shipped (cost {:synthesis 3 :kg-insights 20 :context nil}))
          "putting a derived index on a timer costs strictly more, which is why only the brief has patience"))))

;; =============================================================================
;; The response-level budget: what the host's remaining allowance costs the provider
;; =============================================================================

(def ^:private pre-budget-channel-caps
  "Per-channel caps before hive-mcp b34189c6 (card 20260915194545-38d79f13).
   Nothing read their sum: a response could carry all four full."
  {:async-result 32000 :memory 12000 :blocks 6000 :catchup 4000})

(def ^:private response-allowance
  "The single shared allowance hive-mcp b34189c6 spends in priority order:
   async-result, memory, blocks, catchup."
  32000)

(defn- strict-drain-schedule
  "Drain the buffer one response at a time with `room` chars left for catchup
   on every response, recording `[turn wire-chars]`. `strict?` selects the
   explicit-budget policy under test. Uses the REAL drain."
  [buffer turns room strict?]
  (pb/reset-all!)
  (pb/enqueue! "econ-strict" buffer)
  (vec
   (for [t (range 1 (inc turns))
         :let [got (pb/drain! "econ-strict"
                              (cond-> {:cues #{"konserve"} :char-budget room}
                                strict? (assoc :strict? true :ceiling response-allowance)))]
         :when (seq got)]
     [t (reduce + (map (fn [[k v]] (rank/wire-size k v)) got))])))

(deftest the-response-ceiling-is-the-sum-not-the-parts
  (testing "worst-case chars one response can carry, before and after, from the constants"
    (let [before (reduce + (vals pre-budget-channel-caps))]
      (println (format "worst-case piggyback chars per response: before=%d (~%d tokens) after=%d (~%d tokens)"
                       before (quot before 4) response-allowance (quot response-allowance 4)))
      (is (= 54000 before))
      (is (< response-allowance before)))))

(deftest strict-provider-never-overruns-the-room-the-host-left
  (testing "catchup room left after async+memory+blocks spent most of the allowance"
    (let [buffer (buffer-for {:context "konserve" :kg-insights "konserve" :synthesis "konserve"})
          turns 40
          legacy-cost (carrying-cost turns (legacy-schedule buffer))]
      (doseq [room [500 2000 4000 8000 12000]]
        (let [lax (strict-drain-schedule buffer turns room false)
              strict (strict-drain-schedule buffer turns room true)
              worst (fn [sched] (if (seq sched) (apply max (map second sched)) 0))
              lax-over (count (filter (fn [[_ c]] (> c room)) lax))
              strict-over (count (filter (fn [[_ c]] (> c room)) strict))
              lax-cost (carrying-cost turns lax)
              strict-cost (carrying-cost turns strict)]
          (println (format "room=%-6d one-shot=%-8d | body-count: over-room=%d worst=%-5d cost=%-8d | strict: over-room=%d worst=%-5d cost=%-8d delivered=%d"
                           room legacy-cost
                           lax-over (worst lax) lax-cost
                           strict-over (worst strict) strict-cost
                           (reduce + (map second strict))))
          (is (zero? strict-over)
              (str "strict never emits more wire chars than the room at room=" room))
          (is (every? #(<= (second %) room) strict))))))
  (testing "strict loses nothing a roomier response can carry"
    (let [buffer (buffer-for {:context "konserve" :kg-insights "konserve" :synthesis "konserve"})
          sched (strict-drain-schedule buffer 40 12000 true)]
      (is (= (reduce + (map #(rank/wire-size (key %) (val %)) buffer))
             (reduce + (map second sched)))
          "every block still arrives when room allows"))))

;; =============================================================================
;; Shrinking the block itself: edge lists -> edge counts
;; =============================================================================

(def ^:private real-row
  "A CONTEXT row as the enrichment actually emitted it, copied from a live
   response on 2026-09-15."
  {:id "20260915141355-3dd93547"
   :T "decision"
   :P "# hive-kdenlive :document transport composes layered clips with the fork's route"
   :kg {:depends-on ["20260915131526-419a1aa6" "20260913203009-085e398a"]
        :depended-by ["20260915141356-3d609be1" "20260915141354-4e292c65"
                      "20260915141354-78b34fda"]}})

(deftest context-row-keeps-the-address-and-drops-the-edge-lists
  (testing "lossless BY REFERENCE: the id stays, the neighbours become counts"
    (let [row (enrich/context-row real-row)]
      (is (= (:id real-row) (:id row)) "the address survives, so edges stay reachable")
      (is (= (:P real-row) (:P row)) "the hook survives")
      (is (= {:depends-on 2 :depended-by 3} (:kg row))
          "edge ID lists become per-relation counts"))))

(deftest context-row-is-a-large-shrink-on-a-real-row
  (testing "the dominant block's bulk is neighbour ids, not content"
    (let [before (count (pr-str real-row))
          after (count (pr-str (enrich/context-row real-row)))]
      (println (format "context row: %d -> %d chars (%.0f%% smaller)"
                       before after (* 100.0 (- 1 (/ (double after) before)))))
      (is (< after (* 0.6 before))
          "a row must shrink by more than 40% or this was not worth doing"))))

(deftest context-row-degrades-rather-than-miscounts
  (testing "an unexpected :kg shape is passed through, never counted wrongly"
    (is (= {:id "x" :T "note" :kg "opaque"}
           (enrich/context-row {:id "x" :T "note" :kg "opaque" :extra "dropped"})))
    (is (nil? (:kg (enrich/context-row {:id "x" :T "note"})))
        "no edges means no :kg key at all")))
