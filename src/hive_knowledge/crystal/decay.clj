(ns hive-knowledge.crystal.decay
  (:require [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [malli.core :as m]
            [hive-knowledge.crystal.schema :as s]))

(declare days-since duration-decay-rate decay-candidate? calculate-decay-delta)

(defn days-since
  "Calculate days elapsed since a timestamp string.
   Returns nil if timestamp is nil/empty or unparseable."
  [timestamp-str]
  (when (and timestamp-str (not (str/blank? (str timestamp-str))))
    (rescue nil
      (let [then (java.time.ZonedDateTime/parse (str timestamp-str))
                  now (java.time.ZonedDateTime/now)]
              (.between java.time.temporal.ChronoUnit/DAYS then now)))))

(def ^:private duration-decay-rate
  "Decay rate multiplier per duration tier."
  {"ephemeral" 2.0
   "short"     1.5
   "medium"    1.0
   "long"      0.5})

(defn decay-candidate?
  "Check if entry should be considered for staleness decay.

   Registry key: :cc/decay-candidate"
  ([entry] (decay-candidate? entry {}))
  ([{:keys [access-count duration type] :as _entry}
    {:keys [access-threshold] :or {access-threshold 3}}]
   (and (< (or access-count 0) access-threshold)
        (not= duration "permanent")
        (not= type "axiom"))))

(defn calculate-decay-delta
  "Calculate staleness-beta increase for a decay cycle.

   Registry key: :cc/decay-delta"
  ([entry] (calculate-decay-delta entry {}))
  ([{:keys [access-count last-accessed duration] :as _entry}
    {:keys [recency-days] :or {recency-days 7}}]
   (let [days-idle (or (days-since last-accessed) 30)
         access (max 1 (or access-count 0))]
     (if (< days-idle recency-days)
       0.0
       (let [time-factor (/ (double days-idle) 30.0)
             access-dampening (/ 1.0 (Math/log (+ access 2)))
             rate (get duration-decay-rate (or duration "medium") 1.0)]
         (* time-factor access-dampening rate))))))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> days-since [:=> [:cat s/Timestamp] [:maybe :int]])

(m/=> decay-candidate?
      [:function
       [:=> [:cat s/DecayEntry] :boolean]
       [:=> [:cat s/DecayEntry s/DecayOpts] :boolean]])

(m/=> calculate-decay-delta
      [:function
       [:=> [:cat s/DecayEntry] [:double {:min 0.0}]]
       [:=> [:cat s/DecayEntry s/DecayOpts] [:double {:min 0.0}]]])
