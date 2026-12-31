(ns hive-knowledge.crystal.recall-rules
  (:require [malli.core :as m]
            [hive-knowledge.crystal.schema :as s]))

(declare behavioral-recall? behavioral-recalls has-behavioral-signal?)

(defn behavioral-recall?
  "Is this recall context a behavioral signal?"
  [context]
  (contains? #{:behavioral-success :behavioral-failure :behavioral-correction} context))

(defn mechanical-recall?
  "Is this recall context mechanical/structural (low signal)?"
  [context]
  (contains? #{:catchup-structural :wrap-structural} context))

(defn meaningful-recalls
  "Filter to only meaningful recalls."
  [recalls]
  (remove #(mechanical-recall? (:context %)) recalls))

(defn cross-boundary-recalls
  "Get recalls that cross session/project boundaries."
  [recalls]
  (filter #(contains? #{:cross-session :cross-project} (:context %)) recalls))

(defn has-user-endorsement?
  "Check if any recall has user feedback."
  [recalls]
  (some #(= :user-feedback (:context %)) recalls))

(defn behavioral-recalls
  "Filter to only behavioral signal recalls."
  [recalls]
  (filter #(behavioral-recall? (:context %)) recalls))

(defn has-behavioral-signal?
  "Check if any recall has behavioral outcome data."
  [recalls]
  (some behavioral-recall? (map :context recalls)))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> behavioral-recall? [:=> [:cat :any] :boolean])

(m/=> mechanical-recall? [:=> [:cat :any] :boolean])

(m/=> meaningful-recalls
      [:=> [:cat [:maybe [:sequential s/RecallEvent]]] [:sequential s/RecallEvent]])

(m/=> cross-boundary-recalls
      [:=> [:cat [:maybe [:sequential s/RecallEvent]]] [:sequential s/RecallEvent]])

(m/=> has-user-endorsement?
      [:=> [:cat [:maybe [:sequential s/RecallEvent]]] [:maybe :boolean]])

(m/=> behavioral-recalls
      [:=> [:cat [:maybe [:sequential s/RecallEvent]]] [:sequential s/RecallEvent]])

(m/=> has-behavioral-signal?
      [:=> [:cat [:maybe [:sequential s/RecallEvent]]] [:maybe :boolean]])
