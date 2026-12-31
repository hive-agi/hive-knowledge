;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.kanban.context-for-task.scoring
  "Pure domain helpers — keyword extraction, overlap scoring, merge+rank,
   summary rendering. No I/O, no resolves, no atoms.

   Property-test target: every function here is referentially transparent."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [malli.core :as m]
            [hive-knowledge.kanban.schemas :as ks]))

;; =============================================================================
;; Constants
;; =============================================================================

(def ^:const max-output-chars
  "Maximum output size for compressed context (~750 tokens)."
  3000)

(def stop-words
  "Common words excluded from keyword extraction."
  #{"the" "a" "an" "is" "are" "was" "were" "be" "been" "being"
    "have" "has" "had" "do" "does" "did" "will" "would" "could"
    "should" "may" "might" "shall" "can" "need" "must" "to" "of"
    "in" "for" "on" "with" "at" "by" "from" "as" "into" "through"
    "during" "before" "after" "above" "below" "between" "out" "off"
    "over" "under" "again" "further" "then" "once" "and" "but" "or"
    "nor" "not" "so" "yet" "both" "each" "few" "more" "most" "other"
    "some" "such" "no" "only" "own" "same" "than" "too" "very"
    "this" "that" "these" "those" "it" "its" "we" "our" "you" "your"
    "they" "their" "what" "which" "who" "whom" "how" "when" "where"
    "why" "all" "any" "every" "add" "fix" "update" "implement"
    "create" "make" "use" "new" "task" "todo"})

;; =============================================================================
;; Keyword extraction
;; =============================================================================

(defn extract-keywords
  "Extract significant keywords from task title + description.
   Returns {:keywords [str], :file-paths [str], :tags [str]}."
  [title description]
  (let [text       (str title " " (or description ""))
        file-paths (vec (distinct (re-seq #"[\w._-]+/[\w._-]+(?:/[\w._-]+)*\.[\w]+" text)))
        tags       (vec (distinct (concat
                                   (map second (re-seq #"#([\w-]+)" text))
                                   (map second (re-seq #":([\w-]+)" text)))))
        tokens     (->> (str/split (str/lower-case text) #"[^a-z0-9_-]+")
                        (remove str/blank?)
                        (remove #(< (count %) 3))
                        (remove stop-words)
                        distinct
                        vec)]
    {:keywords   tokens
     :file-paths file-paths
     :tags       tags}))

;; =============================================================================
;; Overlap scoring
;; =============================================================================

(defn keyword-overlap-score
  "Score an entry by keyword overlap with task keywords.
   Returns float 0.0-1.0."
  [keywords entry-text]
  (if (or (empty? keywords) (str/blank? entry-text))
    0.0
    (let [entry-tokens (set (str/split (str/lower-case entry-text) #"[^a-z0-9_-]+"))
          kw-set       (set keywords)
          overlap      (count (set/intersection kw-set entry-tokens))]
      (/ (double overlap) (max 1.0 (double (count kw-set)))))))

;; =============================================================================
;; Merge + rank
;; =============================================================================

(defn merge-and-rank
  "Merge memory results + enrichment results, dedup by ID, re-rank by keyword overlap.
   Returns {:entries [{:id :type :preview :distance :score}], :kg-node-ids [str]}."
  [memory-results enrichment-result keywords]
  (let [memory-ids (mapv :id memory-results)
        enrich-ids (vec (get-in enrichment-result [:kg-node-ids] []))
        all-ids    (vec (distinct (concat memory-ids enrich-ids)))
        entries    (->> memory-results
                        (map (fn [entry]
                               {:id       (:id entry)
                                :type     (:type entry)
                                :preview  (or (:preview entry) "")
                                :distance (:distance entry 1.0)
                                :score    (keyword-overlap-score
                                           keywords
                                           (str (:preview entry) " "
                                                (str/join " " (:tags entry []))))}))
                        (sort-by :score >)
                        vec)]
    {:entries     entries
     :kg-node-ids all-ids}))

;; =============================================================================
;; Render summary
;; =============================================================================

(defn render-summary
  "Render compressed context summary within token budget."
  [task-title entries kg-node-ids]
  (let [sb (StringBuilder.)]
    (.append sb (str "## Context for: " task-title "\n\n"))
    (when (seq entries)
      (.append sb "### Relevant Knowledge\n")
      (doseq [{:keys [type preview]} (take 5 entries)]
        (.append sb (str "- [" (name (or type :note)) "] "
                         (subs preview 0 (min (count preview) 120)) "\n"))))
    (when (seq kg-node-ids)
      (.append sb (str "\n### KG Seeds (" (count kg-node-ids) "): "
                       (str/join ", " (take 5 kg-node-ids)) "\n")))
    (let [s (str sb)]
      (if (> (count s) max-output-chars)
        (subs s 0 max-output-chars)
        s))))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> extract-keywords [:=> [:cat [:maybe :string] [:maybe :string]] ks/Keywords])

(m/=> keyword-overlap-score
      [:=> [:cat [:maybe [:sequential :string]] [:maybe :string]]
       [:double {:min 0.0 :max 1.0}]])

(def ^:private Hit
  [:map [:id :any]
   [:type {:optional true} :any]
   [:preview {:optional true} [:maybe :string]]
   [:distance {:optional true} :any]
   [:tags {:optional true} [:maybe [:sequential :string]]]])

(m/=> merge-and-rank
      [:=> [:cat [:maybe [:sequential Hit]]
            [:maybe [:map [:kg-node-ids {:optional true} [:maybe [:sequential :any]]]]]
            [:maybe [:sequential :string]]]
       ks/Ranked])

(m/=> render-summary
      [:=> [:cat :any
            [:maybe [:sequential [:map [:type {:optional true} [:maybe [:or :keyword :string]]]
                                  [:preview :string]]]]
            [:maybe [:sequential :any]]]
       [:string {:max 3000}]])
