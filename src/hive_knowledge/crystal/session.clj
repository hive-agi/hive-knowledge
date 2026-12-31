(ns hive-knowledge.crystal.session
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-knowledge.crystal.lifecycle-schema :as ls]))

(declare session-id session-tag extract-session-from-tags session-start-tracker default-agent-key record-session-start! get-session-start reset-session-start! session-timing-metadata)

(defn session-id
  "Generate a session identifier for today."
  []
  (let [now (java.time.LocalDateTime/now)
        fmt (java.time.format.DateTimeFormatter/ofPattern "yyyy-MM-dd")]
    (.format now fmt)))

(defn session-tag
  "Create a session scope tag."
  ([] (str "session:" (session-id)))
  ([date-str] (str "session:" date-str)))

(defn extract-session-from-tags
  "Extract session identifier from tags."
  [tags]
  (some #(when (str/starts-with? % "session:")
           (subs % 8))
        tags))

(defonce ^{:private true
           :doc "Per-agent session start times. Map of agent-id -> Instant."}
  session-start-tracker
  (atom {}))

(def ^:private default-agent-key "_global")

(defn record-session-start!
  "Record session start timestamp for an agent. Idempotent per agent-id."
  ([] (record-session-start! nil))
  ([agent-id]
   (let [k (or agent-id default-agent-key)
         now (java.time.Instant/now)]
     (swap! session-start-tracker
            (fn [m] (if (contains? m k) m (assoc m k now))))
     (get @session-start-tracker k))))

(defn get-session-start
  "Get recorded session start time for an agent."
  ([] (get-session-start nil))
  ([agent-id]
   (let [k (or agent-id default-agent-key)]
     (or (get @session-start-tracker k)
         (when-not (= k default-agent-key)
           (get @session-start-tracker default-agent-key))))))

(defn reset-session-start!
  "Reset session start tracker for an agent."
  ([] (reset! session-start-tracker {}))
  ([agent-id]
   (let [k (or agent-id default-agent-key)]
     (swap! session-start-tracker dissoc k))))

(defn session-timing-metadata
  "Compute session timing metadata from start and end instants."
  [start-instant end-instant]
  (let [duration-minutes (if (and start-instant end-instant)
                           (.between java.time.temporal.ChronoUnit/MINUTES
                                     start-instant end-instant)
                           0)]
    {:session-start (some-> start-instant .toString)
     :session-end (.toString end-instant)
     :duration-minutes duration-minutes}))

;; =============================================================================
;; Contracts
;; =============================================================================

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
