;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.task-timeline.time
  "Time coercion and month arithmetic. Pure."
  (:require [clojure.string :as str]
            [hive-knowledge.task-timeline.schema :as s]
            [malli.core :as m])
  (:import [java.time Instant OffsetDateTime YearMonth ZoneId ZonedDateTime]
           [java.time.format DateTimeFormatter]
           [java.util Date]))

(def ^:private compact-offset
  (DateTimeFormatter/ofPattern "yyyy-MM-dd'T'HH:mm:ss[.SSS]Z"))

(def ^:private parsers
  [#(.toEpochMilli (Instant/parse %))
   #(.toEpochMilli (.toInstant (OffsetDateTime/parse %)))
   #(.toEpochMilli (.toInstant (ZonedDateTime/parse %)))
   #(.toEpochMilli (.toInstant (OffsetDateTime/parse % compact-offset)))])

(defn- parse-ms [text]
  (some (fn [parse] (try (parse text) (catch Exception _ nil))) parsers))

(defn ->ms
  "TimeLike -> epoch ms, or nil when it is not a usable time."
  [t]
  (let [ms (cond
             (integer? t)          (long t)
             (instance? Date t)    (.getTime ^Date t)
             (instance? Instant t) (.toEpochMilli ^Instant t)
             (string? t)           (when-not (str/blank? t) (parse-ms (str/trim t)))
             :else                 nil)]
    (when (and ms (m/validate s/Ms ms)) ms)))

(m/=> ->ms [:=> [:cat :any] [:maybe s/Ms]])

(defn month-of
  "Epoch ms -> \"YYYY-MM\" in `zone` (default UTC)."
  ([ms] (month-of ms "UTC"))
  ([ms zone]
   (str (YearMonth/from (.atZone (Instant/ofEpochMilli ms) (ZoneId/of (or zone "UTC")))))))

(m/=> month-of [:function
                [:=> [:cat s/Ms] s/Month]
                [:=> [:cat s/Ms [:maybe :string]] s/Month]])

(defn months-between
  "Inclusive dense month range; empty when `from` is after `to`."
  [from to]
  (let [end (YearMonth/parse to)]
    (->> (iterate #(.plusMonths ^YearMonth % 1) (YearMonth/parse from))
         (take-while #(not (.isAfter ^YearMonth % end)))
         (mapv str))))

(m/=> months-between [:=> [:cat s/Month s/Month] [:vector s/Month]])
