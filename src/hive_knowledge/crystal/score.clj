(ns hive-knowledge.crystal.score
  (:require [malli.core :as m]
            [hive-knowledge.crystal.schema :as s]))

(def recall-weights
  "Weights for different recall contexts.
   Higher = more meaningful signal for promotion."
  {:catchup-structural 0.1
   :wrap-structural 0.1
   :explicit-reference 1.0
   :cross-session 2.0
   :cross-project 3.0
   :user-feedback 5.0
   :behavioral-success 2.0
   :behavioral-failure 0.0
   :behavioral-correction -2.0})

(def promotion-thresholds
  "Score thresholds for promotion between durations."
  {:ephemeral->short 5.0
   :short->medium 10.0
   :medium->long 15.0
   :long->permanent 25.0})

(defn calculate-promotion-score
  "Calculate promotion score from recall history.

   Input: [{:context kw :count n} ...]
   Output: {:score double :breakdown [{:context :weight :count :contribution}]}

   Registry key: :cc/promotion-score"
  [recalls]
  (let [breakdown (for [{:keys [context count] :or {count 1}} recalls
                        :let [weight (get recall-weights context 1.0)
                              contribution (* weight count)]]
                    {:context context
                     :weight weight
                     :count count
                     :contribution contribution})
        total-score (reduce + 0.0 (map :contribution breakdown))]
    {:score total-score
     :breakdown (vec breakdown)}))

(defn current-duration->next
  "Map current duration to next tier on the ladder
   ephemeral < short < medium < long < permanent.

   The keyword and the string spelling of a duration agree, and the legacy
   aliases short-term / long-term name the short / long tiers (as in
   `threshold-for-duration`). Anything unrecognised, nil included, maps to
   :medium."
  [duration]
  (case (some-> duration name)
    "ephemeral" :short
    ("short" "short-term") :medium
    "medium" :long
    ("long" "long-term") :permanent
    "permanent" :permanent
    :medium))

(defn threshold-for-duration
  "Get promotion threshold for current duration."
  [duration]
  (case (keyword duration)
    :ephemeral (:ephemeral->short promotion-thresholds)
    :short (:short->medium promotion-thresholds)
    :short-term (:short->medium promotion-thresholds)
    :medium (:medium->long promotion-thresholds)
    :long (:long->permanent promotion-thresholds)
    :long-term (:long->permanent promotion-thresholds)
    :permanent Double/MAX_VALUE
    10.0))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> calculate-promotion-score
      [:=> [:cat [:maybe [:sequential s/Recall]]] s/PromotionScore])

(m/=> current-duration->next [:=> [:cat s/DurationInput] s/NextDuration])

(m/=> threshold-for-duration [:=> [:cat s/DurationInput] :double])
