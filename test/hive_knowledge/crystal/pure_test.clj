(ns hive-knowledge.crystal.pure-test
  "Trifecta for the crystal pure stratum: score, decay, scope, recall,
   recall-rules and prompt-format.

   Property, mutation and golden facets are synthesized from
   `hive-knowledge.crystal.schema` with `deftrifecta-from-schema`. Each :rel is a
   spec written from the docstring, not a copy of the body. The last test is the
   contract-coverage gate over the same files."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-schemas.coverage :as cov]
            [hive-schemas.test :as hst]
            [hive-knowledge.crystal.decay :as decay]
            [hive-knowledge.crystal.prompt-format :as pfmt]
            [hive-knowledge.crystal.recall :as recall]
            [hive-knowledge.crystal.recall-rules :as rules]
            [hive-knowledge.crystal.schema :as s]
            [hive-knowledge.crystal.score :as score]
            [hive-knowledge.crystal.scope :as scope]))

;; =============================================================================
;; score
;; =============================================================================

(def ^:private RecallsIn [:sequential [:map [:context s/RecallContext] [:count s/Count]]])

(hst/deftrifecta-from-schema promotion-score-law
  hive-knowledge.crystal.score/calculate-promotion-score
  {:in          RecallsIn
   :out         s/PromotionScore
   :rel         (fn [in out]
                  (and (= (count in) (count (:breakdown out)))
                       (= (map :context in) (map :context (:breakdown out)))
                       (= (:score out) (reduce + 0.0 (map :contribution (:breakdown out))))
                       (every? #(= (:contribution %) (* (:weight %) (:count %))) (:breakdown out))))
   :golden-path "test/golden/crystal/promotion-score.edn"
   :num-tests   150})

(def ^:private NextTierIn
  ;; the closed duration vocabulary, both spellings
  s/Duration)

(hst/deftrifecta-from-schema next-tier-law
  hive-knowledge.crystal.score/current-duration->next
  {:in          NextTierIn
   :out         s/NextDuration
   :rel         (fn [d out]
                  (= out ({"ephemeral" :short "short" :medium "short-term" :medium
                           "medium" :long "long" :permanent "long-term" :permanent
                           "permanent" :permanent}
                          (name d))))
   :golden-path "test/golden/crystal/next-tier.edn"
   :num-tests   100})

(hst/deftrifecta-from-schema threshold-law
  hive-knowledge.crystal.score/threshold-for-duration
  {:in          s/Duration
   :out         [:double {:min 5.0}]
   :rel         (fn [d out]
                  (= out ({"ephemeral" 5.0 "short" 10.0 "short-term" 10.0 "medium" 15.0
                           "long" 25.0 "long-term" 25.0 "permanent" Double/MAX_VALUE}
                          (name d))))
   :golden-path "test/golden/crystal/threshold.edn"
   :num-tests   100})

(deftest duration-spellings-agree
  ;; an earlier bug report: the keyword and the string spelling of a
  ;; duration name the same tier, so they must promote to the same next tier.
  ;; :long-term once fell through to the default :medium.
  (doseq [d ["ephemeral" "short" "short-term" "medium" "long" "long-term" "permanent"]]
    (is (= (score/current-duration->next d)
           (score/current-duration->next (keyword d)))
        (str "spellings disagree for " d)))
  (is (= :permanent (score/current-duration->next "long-term")))
  (is (= :permanent (score/current-duration->next :long-term)))
  (is (= :medium (score/current-duration->next :short-term)))
  (is (= :medium (score/current-duration->next nil)) "unknown input keeps the default"))

;; =============================================================================
;; decay
;; =============================================================================

(def ^:private DecayIn
  ;; no :last-accessed, so days-idle is the documented 30-day default and the
  ;; delta does not depend on the clock
  [:cat [:map [:access-count s/Count]
         [:duration [:enum "ephemeral" "short" "medium" "long" "permanent"]]]])

(hst/deftrifecta-from-schema decay-delta-law
  hive-knowledge.crystal.decay/calculate-decay-delta
  {:in          DecayIn
   :out         [:double {:min 0.0}]
   :rel         (fn [[{:keys [access-count duration]}] out]
                  (= out (* (/ 1.0 (Math/log (+ (max 1 access-count) 2)))
                            ({"ephemeral" 2.0 "short" 1.5 "medium" 1.0 "long" 0.5
                              "permanent" 1.0} duration))))
   :golden-path "test/golden/crystal/decay-delta.edn"
   :num-tests   150})

(def ^:private CandidateIn
  [:cat [:map [:access-count s/Count]
         [:duration [:enum "ephemeral" "short" "medium" "long" "permanent"]]
         [:type [:enum "axiom" "note" "decision"]]]])

(hst/deftrifecta-from-schema decay-candidate-law
  hive-knowledge.crystal.decay/decay-candidate?
  {:in          CandidateIn
   :out         :boolean
   :rel         (fn [[{:keys [access-count duration type]}] out]
                  (= out (and (<= access-count 2) (not= duration "permanent") (not= type "axiom"))))
   :golden-path "test/golden/crystal/decay-candidate.edn"
   :num-tests   150})

(deftest days-since-is-nil-for-the-unusable
  (is (nil? (decay/days-since nil)))
  (is (nil? (decay/days-since "  ")))
  (is (nil? (decay/days-since "yesterday")))
  (is (= 0 (decay/days-since (str (java.time.ZonedDateTime/now))))))

;; =============================================================================
;; scope
;; =============================================================================

(def ^:private XpollIn
  [:cat [:map [:tags [:vector [:enum "xpoll:project:a" "xpoll:project:b" "xpoll:project:c"
                               "session:x" "other"]]]]])

(defn- xpoll-of [tags]
  (set (for [t tags :when (str/starts-with? t "xpoll:project:")] (subs t 14))))

(hst/deftrifecta-from-schema xpoll-projects-law
  hive-knowledge.crystal.scope/extract-xpoll-projects
  {:in          XpollIn
   :out         [:set :string]
   :rel         (fn [[{:keys [tags]}] out] (= out (xpoll-of tags)))
   :golden-path "test/golden/crystal/xpoll-projects.edn"
   :num-tests   100})

(hst/deftrifecta-from-schema scope-count-law
  hive-knowledge.crystal.scope/scope-count
  {:in          XpollIn
   :out         [:int {:min 0}]
   :rel         (fn [[{:keys [tags]}] out] (= out (count (xpoll-of tags))))
   :golden-path "test/golden/crystal/scope-count.edn"
   :num-tests   100})

;; =============================================================================
;; recall-rules
;; =============================================================================

(def ^:private RecallEventsIn [:sequential [:map [:context s/RecallContext]]])

(def ^:private mechanical #{:catchup-structural :wrap-structural})

(hst/deftrifecta-from-schema meaningful-recalls-law
  hive-knowledge.crystal.recall-rules/meaningful-recalls
  {:in          RecallEventsIn
   :out         [:sequential s/RecallEvent]
   :rel         (fn [in out]
                  (and (not-any? #(mechanical (:context %)) out)
                       (= (count out) (count (remove #(mechanical (:context %)) in)))))
   :golden-path "test/golden/crystal/meaningful-recalls.edn"
   :num-tests   100})

(hst/deftrifecta-from-schema behavioral-signal-law
  hive-knowledge.crystal.recall-rules/has-behavioral-signal?
  {:in          RecallEventsIn
   :out         [:maybe :boolean]
   :rel         (fn [in out]
                  (= (boolean out)
                     (boolean (some #{:behavioral-success :behavioral-failure :behavioral-correction}
                                    (map :context in)))))
   :golden-path "test/golden/crystal/behavioral-signal.edn"
   :num-tests   100})

;; =============================================================================
;; recall
;; =============================================================================

(hst/deftrifecta-from-schema aggregate-recalls-law
  hive-knowledge.crystal.recall/aggregate-recalls
  {:in          RecallEventsIn
   :out         [:sequential s/CountedRecall]
   :rel         (fn [in out]
                  (and (= (count in) (reduce + 0 (map :count out)))
                       (= (frequencies (map :context in)) (into {} (map (juxt :context :count)) out))
                       (apply >= (concat (map :count out) [0]))))
   :golden-path "test/golden/crystal/aggregate-recalls.edn"
   :num-tests   100})

(def ^:private MergeIn
  [:cat
   [:vector {:max 4} [:map [:context s/RecallContext] [:count s/Count]]]
   RecallEventsIn])

(hst/deftrifecta-from-schema merge-recall-histories-law
  hive-knowledge.crystal.recall/merge-recall-histories
  {:in          MergeIn
   :out         [:vector s/CountedRecall]
   ;; `existing` is a history: one entry per context, a later duplicate wins
   :rel         (fn [[existing events] out]
                  (and (= (merge-with + (into {} (map (juxt :context :count)) existing)
                                      (frequencies (map :context events)))
                          (into {} (map (juxt :context :count)) out))
                       (apply >= (concat (map :count out) [0]))))
   :golden-path "test/golden/crystal/merge-recall-histories.edn"
   :num-tests   100})

(def ^:private DetectIn
  [:cat [:map
         [:source [:enum "feedback" "catchup" "wrap" "agent"]]
         [:session [:enum "s1" "s2"]]
         [:project [:enum "p1" "p2"]]
         [:entry-session [:enum "s1" "s2"]]
         [:entry-project [:enum "p1" "p2"]]
         [:explicit? :boolean]]])

(hst/deftrifecta-from-schema detect-context-law
  hive-knowledge.crystal.recall/detect-recall-context
  {:in          DetectIn
   :out         s/DetectedContext
   :rel         (fn [[{:keys [source session project entry-session entry-project explicit?]}] out]
                  (cond
                    (= source "feedback")          (= out :user-feedback)
                    explicit?                      (= out :explicit-reference)
                    (not= project entry-project)   (= out :cross-project)
                    (not= session entry-session)   (= out :cross-session)
                    (= source "catchup")           (= out :catchup-structural)
                    (= source "wrap")              (= out :wrap-structural)
                    :else                          (= out :explicit-reference)))
   :golden-path "test/golden/crystal/detect-context.edn"
   :num-tests   200})

(hst/deftrifecta-from-schema classify-intent-law
  hive-knowledge.crystal.recall/classify-query-intent
  {:in          [:cat [:enum "decision" "convention" "note"]
                 [:vector [:enum "session-summary" "session-notes" "session-progress" "ephemeral" "x"]]
                 [:enum "catchup" "wrap" "agent"]]
   :out         s/QueryIntent
   :rel         (fn [[_ tags caller] out]
                  (cond
                    (and (= caller "catchup") (some #{"session-summary" "session-notes"} tags))
                    (= out :catchup-structural)
                    (and (= caller "wrap") (some #{"session-progress" "ephemeral"} tags))
                    (= out :wrap-structural)
                    :else (= out :explicit-reference)))
   :golden-path "test/golden/crystal/classify-intent.edn"
   :num-tests   150})

;; =============================================================================
;; prompt-format
;; =============================================================================

(hst/deftrifecta-from-schema truncate-law
  hive-knowledge.crystal.prompt-format/truncate
  {:in          [:cat :string [:int {:min 0 :gen/max 40}]]
   :out         :string
   :rel         (fn [[x n] out]
                  (and (= (count out) (min n (count x)))
                       (str/starts-with? x out)))
   :golden-path "test/golden/crystal/truncate.edn"
   :num-tests   200})

(defn- field
  "The value of a shout field the way the formatters read it: the full key
   wins over the abbreviated key whenever it is non-nil, even when it is an
   empty string (so {:message \"\" :m \"0\"} reads as \"\")."
  [sh full abbrev]
  (let [v (get sh full)] (if (nil? v) (get sh abbrev) v)))

(defn- blank-field? [v] (or (nil? v) (and (string? v) (str/blank? v))))

(defn- empty-shout-oracle?
  "Spec of shout-empty?: every identifying and body field is nil or blank."
  [sh]
  (every? (fn [[full abbrev]] (blank-field? (field sh full abbrev)))
          [[:agent-id :a] [:event-type :e] [:message :m] [:task :t]]))

(hst/deftrifecta-from-schema shout-empty-law
  hive-knowledge.crystal.prompt-format/shout-empty?
  {:in          s/Shout
   :out         :boolean
   :rel         (fn [in out] (= out (empty-shout-oracle? in)))
   :golden-path "test/golden/crystal/shout-empty.edn"
   :num-tests   200})

(hst/deftrifecta-from-schema format-shout-law
  hive-knowledge.crystal.prompt-format/format-shout
  {:in          s/Shout
   :out         :string
   :rel         (fn [in out]
                  (let [msg  (or (:message in) (:m in))
                        task (or (:task in) (:t in))
                        body (cond (and msg (not (str/blank? msg)))   msg
                                   (and task (not (str/blank? task))) task
                                   :else "")]
                    (and (str/starts-with? out "- [") (str/ends-with? out body))))
   :golden-path "test/golden/crystal/format-shout.edn"
   :num-tests   200})

(hst/deftrifecta-from-schema format-shouts-law
  hive-knowledge.crystal.prompt-format/format-shouts
  {:in          s/Shouts
   :out         :string
   :rel         (fn [in out]
                  (= (= out "(no hivemind activity)")
                     (every? empty-shout-oracle? in)))
   :golden-path "test/golden/crystal/format-shouts.edn"
   :num-tests   150})

(hst/deftrifecta-from-schema scope-shouts-law
  hive-knowledge.crystal.prompt-format/scope-shouts
  {:in          [:cat s/Shouts [:maybe [:enum "p1" "p2"]] [:maybe [:vector [:enum "a1" "a2"]]]]
   :out         [:sequential s/Shout]
   :rel         (fn [[shouts project agents] out]
                  (and (every? (set shouts) out)
                       (<= (count out) (count shouts))
                       (or project (seq agents) (= (vec out) (vec shouts)))))
   :golden-path "test/golden/crystal/scope-shouts.edn"
   :num-tests   100})

(hst/deftrifecta-from-schema git-commits-law
  hive-knowledge.crystal.prompt-format/format-git-commits
  {:in          [:vector :string]
   :out         :string
   :rel         (fn [in out]
                  (if (empty? in)
                    (= out "(no commits)")
                    (= out (str/join "\n" (map #(str "- " %) in)))))
   :golden-path "test/golden/crystal/git-commits.edn"
   :num-tests   100})

(hst/deftrifecta-from-schema stats-header-law
  hive-knowledge.crystal.prompt-format/format-stats-header
  {:in          [:map [:duration :int] [:created-count :int] [:accessed-count :int]
                 [:recall-count :int] [:shout-count :int] [:kg-edge-count :int]
                 [:kanban-mvs-count :int]]
   :out         :string
   :rel         (fn [in out]
                  (and (= 7 (count (str/split-lines out)))
                       (str/starts-with? out (str "**Duration**: " (:duration in) " minutes\n"))
                       (str/ends-with? out (str "**Kanban movements**: " (:kanban-mvs-count in)))))
   :golden-path "test/golden/crystal/stats-header.edn"
   :num-tests   100})

(hst/deftrifecta-from-schema assemble-wrap-prompt-law
  hive-knowledge.crystal.prompt-format/assemble-wrap-prompt
  {:in          [:cat :string :string [:vector [:tuple :string :string]]]
   :out         :string
   :rel         (fn [[sys header sections] out]
                  (and (str/starts-with? out sys)
                       (str/includes? out (str "\n\n---\n\n## Session Data\n\n" header "\n\n"))
                       (every? (fn [[heading text]] (str/includes? out (str "### " heading "\n" text)))
                               sections)))
   :golden-path "test/golden/crystal/assemble-wrap-prompt.edn"
   :num-tests   100})

;; =============================================================================
;; Contract coverage gate
;; =============================================================================

(cov/deftest-contract-coverage crystal-pure-stratum-is-contracted
  {:paths  ["src/hive_knowledge/crystal/score.clj"
            "src/hive_knowledge/crystal/decay.clj"
            "src/hive_knowledge/crystal/scope.clj"
            "src/hive_knowledge/crystal/recall.clj"
            "src/hive_knowledge/crystal/recall_rules.clj"
            "src/hive_knowledge/crystal/prompt_format.clj"
            ;; the facade: its `(def x other/x)` aliases need their own contracts
            "src/hive_knowledge/crystal/core.clj"]
   :exempt {}})
