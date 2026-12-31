(ns hive-knowledge.crystal.scope
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-knowledge.crystal.schema :as s]))

(declare extract-xpoll-projects scope-count)

(defn extract-xpoll-projects
  "Extract distinct project IDs from scope tags."
  [entry]
  (let [tags (or (:tags entry) [])]
    (->> tags
         (filter #(str/starts-with? % "xpoll:project:"))
         (map #(subs % (count "xpoll:project:")))
         set)))

(defn scope-count
  "Count distinct scope accesses for this entry."
  [entry]
  (count (extract-xpoll-projects entry)))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> extract-xpoll-projects [:=> [:cat s/TaggedEntry] [:set :string]])

(m/=> scope-count [:=> [:cat s/TaggedEntry] nat-int?])
