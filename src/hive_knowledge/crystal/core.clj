;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.crystal.core
  "Crystal core intelligence — promotion scoring, decay calculation,
   session tracking, and crystallization rules.

   Moved from hive-mcp.crystal.core (FOSS) to hive-knowledge (addon).
   Registered via IAddon extension registry with opaque keys :cc/*.

   Extension keys:
     :cc/promotion-score    — calculate-promotion-score
     :cc/should-promote     — should-promote?
     :cc/should-demote      — should-demote?
     :cc/decay-delta        — calculate-decay-delta
     :cc/decay-candidate    — decay-candidate?
     :cc/summarize-progress — summarize-session-progress (LLM-powered)
     :cc/summarize-memory   — summarize-memory-activity (LLM-powered)
     :cc/task-to-note       — task-to-progress-note"
  (:require [hive-knowledge.crystal.recall-rules :as recall-rules]
            [hive-knowledge.crystal.decay :as decay]
            [hive-knowledge.crystal.score :as score]
            [hive-knowledge.crystal.session :as session]
            [hive-knowledge.crystal.scope :as scope]
            [hive-knowledge.crystal.summarize :as summarize]
            [hive-knowledge.crystal.util :as util]
            [malli.core :as m]
            [hive-knowledge.crystal.schema :as s]
            [hive-knowledge.crystal.lifecycle-schema :as ls]))

;; =============================================================================
;; Promotion / Demotion Decisions (depend on score + scope-boost)
;; =============================================================================

(defn scope-boost
  "Compute promotion score boost from scope breadth.
   Delegates to gx/score extension if available."
  [entry]
  (if-let [f (util/try-resolve-sym 'hive-mcp.extensions.registry/get-extension)]
    (if-let [score-fn (f :gx/score)]
      (score-fn entry)
      0.0)
    0.0))

(defn should-promote?
  "Determine if a memory entry should be promoted.

   Input: entry map with :duration and :recalls
   Output: {:promote? bool :current-score :threshold :next-duration}

   Registry key: :cc/should-promote"
  ([entry] (should-promote? entry {}))
  ([{:keys [duration recalls] :as entry}
    {:keys [behavioral-adjustment scope-boost-override]
     :or {behavioral-adjustment 0.0
          scope-boost-override 0.0}}]
   (let [{:keys [score]} (score/calculate-promotion-score recalls)
         xpoll-boost (if (zero? scope-boost-override)
                       (scope-boost entry)
                       scope-boost-override)
         adjusted-score (+ score behavioral-adjustment xpoll-boost)
         threshold (score/threshold-for-duration duration)
         should? (>= adjusted-score threshold)]
     {:promote? should?
      :current-score adjusted-score
      :base-score score
      :behavioral-adjustment behavioral-adjustment
      :scope-boost-override xpoll-boost
      :threshold threshold
      :next-duration (when should? (score/current-duration->next duration))})))

(defn should-demote?
  "Determine if a memory entry should be demoted.

   Registry key: :cc/should-demote"
  [{:keys [duration] :as _entry} behavioral-adjustment]
  (let [demote? (< behavioral-adjustment -3.0)
        prev-duration (case (keyword duration)
                        :permanent :long
                        :long :medium
                        :medium :short
                        :short :ephemeral
                        :ephemeral :ephemeral
                        :short)]
    {:demote? demote?
     :reason (when demote? :behavioral-corrections)
     :behavioral-adjustment behavioral-adjustment
     :prev-duration (when demote? prev-duration)}))

;; =============================================================================
;; Public Re-exports (registry + backward compat)
;; =============================================================================

(defn mechanical-recall? [& args] (apply recall-rules/mechanical-recall? args))
(defn meaningful-recalls [& args] (apply recall-rules/meaningful-recalls args))
(defn cross-boundary-recalls [& args] (apply recall-rules/cross-boundary-recalls args))
(defn has-user-endorsement? [& args] (apply recall-rules/has-user-endorsement? args))
(defn behavioral-recall? [& args] (apply recall-rules/behavioral-recall? args))
(defn behavioral-recalls [& args] (apply recall-rules/behavioral-recalls args))
(defn has-behavioral-signal? [& args] (apply recall-rules/has-behavioral-signal? args))

(defn days-since [& args] (apply decay/days-since args))
(defn decay-candidate? [& args] (apply decay/decay-candidate? args))
(defn calculate-decay-delta [& args] (apply decay/calculate-decay-delta args))

(def recall-weights score/recall-weights)
(def promotion-thresholds score/promotion-thresholds)
(defn calculate-promotion-score [& args] (apply score/calculate-promotion-score args))
(defn current-duration->next [& args] (apply score/current-duration->next args))
(defn threshold-for-duration [& args] (apply score/threshold-for-duration args))

(defn session-id [& args] (apply session/session-id args))
(defn session-tag [& args] (apply session/session-tag args))
(defn extract-session-from-tags [& args] (apply session/extract-session-from-tags args))
(defn record-session-start! [& args] (apply session/record-session-start! args))
(defn get-session-start [& args] (apply session/get-session-start args))
(defn reset-session-start! [& args] (apply session/reset-session-start! args))
(defn session-timing-metadata [& args] (apply session/session-timing-metadata args))

(defn extract-xpoll-projects [& args] (apply scope/extract-xpoll-projects args))
(defn scope-count [& args] (apply scope/scope-count args))

(defn task-to-progress-note [& args] (apply summarize/task-to-progress-note args))
(defn summarize-session-progress [& args] (apply summarize/summarize-session-progress args))
(defn summarize-memory-activity [& args] (apply summarize/summarize-memory-activity args))

;; session / summarize aliases: the same contracts as their targets.

(m/=> session-id [:=> [:cat] ls/SessionDate])

(m/=> session-tag
      [:function
       [:=> [:cat] ls/SessionTag]
       [:=> [:cat :any] ls/SessionTag]])

(m/=> extract-session-from-tags [:=> [:cat ls/StringColl] [:maybe :string]])

(m/=> record-session-start!
      [:function
       [:=> [:cat] ls/Instant]
       [:=> [:cat ls/AgentKey] ls/Instant]])

(m/=> get-session-start
      [:function
       [:=> [:cat] [:maybe ls/Instant]]
       [:=> [:cat ls/AgentKey] [:maybe ls/Instant]]])

(m/=> reset-session-start!
      [:function
       [:=> [:cat] ls/SessionTracker]
       [:=> [:cat ls/AgentKey] ls/SessionTracker]])

(m/=> session-timing-metadata
      [:=> [:cat [:maybe ls/Instant] ls/Instant] ls/SessionTiming])

(m/=> task-to-progress-note [:=> [:cat ls/CompletedTask] ls/MemoryNote])

(m/=> summarize-session-progress
      [:function
       [:=> [:cat ls/Notes ls/AnyColl] [:maybe ls/WrapNote]]
       [:=> [:cat ls/Notes ls/AnyColl ls/Harvested] [:maybe ls/WrapNote]]])

(m/=> summarize-memory-activity
      [:function
       [:=> [:cat ls/MemoryActivity] [:maybe ls/WrapNote]]
       [:=> [:cat ls/MemoryActivity ls/Harvested] [:maybe ls/WrapNote]]])

;; =============================================================================
;; Contracts
;; =============================================================================
;; A `(def x other/x)` alias captures the VALUE of the target, so
;; instrumenting the target never reaches a caller that goes through this
;; facade. Each alias carries its own contract, the same one as its target.

(def ^:private PromoteEntry
  [:map
   [:duration {:optional true} s/DurationInput]
   [:recalls {:optional true} [:maybe [:sequential s/Recall]]]])

(def ^:private PromoteOpts
  [:map
   [:behavioral-adjustment {:optional true} number?]
   [:scope-boost-override {:optional true} number?]])

(def ^:private PromoteVerdict
  [:map
   [:promote? :boolean]
   [:current-score number?]
   [:base-score :double]
   [:behavioral-adjustment number?]
   [:scope-boost-override number?]
   [:threshold :double]
   [:next-duration [:maybe s/NextDuration]]])

(m/=> scope-boost [:=> [:cat :map] number?])

(m/=> should-promote?
      [:function
       [:=> [:cat PromoteEntry] PromoteVerdict]
       [:=> [:cat PromoteEntry PromoteOpts] PromoteVerdict]])

(m/=> should-demote?
      [:=> [:cat :map number?]
       [:map
        [:demote? :boolean]
        [:reason [:maybe [:enum :behavioral-corrections]]]
        [:behavioral-adjustment number?]
        [:prev-duration [:maybe [:enum :ephemeral :short :medium :long]]]]])

(m/=> mechanical-recall? [:=> [:cat :any] :boolean])

(m/=> meaningful-recalls
      [:=> [:cat [:maybe [:sequential s/RecallEvent]]] [:sequential s/RecallEvent]])

(m/=> cross-boundary-recalls
      [:=> [:cat [:maybe [:sequential s/RecallEvent]]] [:sequential s/RecallEvent]])

(m/=> has-user-endorsement?
      [:=> [:cat [:maybe [:sequential s/RecallEvent]]] [:maybe :boolean]])

(m/=> behavioral-recall? [:=> [:cat :any] :boolean])

(m/=> behavioral-recalls
      [:=> [:cat [:maybe [:sequential s/RecallEvent]]] [:sequential s/RecallEvent]])

(m/=> has-behavioral-signal?
      [:=> [:cat [:maybe [:sequential s/RecallEvent]]] [:maybe :boolean]])

(m/=> days-since [:=> [:cat s/Timestamp] [:maybe :int]])

(m/=> decay-candidate?
      [:function
       [:=> [:cat s/DecayEntry] :boolean]
       [:=> [:cat s/DecayEntry s/DecayOpts] :boolean]])

(m/=> calculate-decay-delta
      [:function
       [:=> [:cat s/DecayEntry] [:double {:min 0.0}]]
       [:=> [:cat s/DecayEntry s/DecayOpts] [:double {:min 0.0}]]])

(m/=> calculate-promotion-score
      [:=> [:cat [:maybe [:sequential s/Recall]]] s/PromotionScore])

(m/=> current-duration->next [:=> [:cat s/DurationInput] s/NextDuration])

(m/=> threshold-for-duration [:=> [:cat s/DurationInput] :double])

(m/=> extract-xpoll-projects [:=> [:cat s/TaggedEntry] [:set :string]])

(m/=> scope-count [:=> [:cat s/TaggedEntry] nat-int?])

(comment
  (calculate-promotion-score
   [{:context :explicit-reference :count 2}
    {:context :cross-session :count 1}
    {:context :catchup-structural :count 5}])

  (should-promote? {:duration :ephemeral
                    :recalls [{:context :explicit-reference :count 3}
                              {:context :cross-session :count 1}]}))
