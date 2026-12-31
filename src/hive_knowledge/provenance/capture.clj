;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.provenance.capture
  "Pure Calculations for file-level KG provenance.

   All functions are pure — no IO, no requiring-resolve. Inputs are
   source-code strings; outputs are plain Clojure data.

   Reuses structural/parse for forms-diff and file-outline.
   DDD: Calculation layer in the IO Sandwich pattern."
  (:require [hive-shape.parse :as parse]
            [clojure.string :as str]
            [malli.core :as m]))

;; A structural diff as produced by `structural-diff` / `parse/forms-diff`.
(def Diff
  "Malli schema for the structural-diff value the pure fns below consume."
  [:map
   [:added [:vector :map]]
   [:removed [:vector :map]]
   [:changed [:vector :map]]])

;; =============================================================================
;; Structural Diff (delegates to parse/forms-diff)
;; =============================================================================

(defn structural-diff
  "Compare old and new source strings structurally.

   Input:  old-source — string of original source (nil if file is new)
           new-source — string of modified source (nil if file was deleted)
   Output: {:added [{:name :type :line}]
            :removed [{:name :type :line}]
            :changed [{:name :type :old-line :new-line :complexity-delta}]}
           or nil when both inputs are nil"
  [old-source new-source]
  (cond
    (and (nil? old-source) (nil? new-source))
    nil

    ;; New file — all forms are added
    (nil? old-source)
    (let [outline (parse/file-outline new-source)
          named-forms (filter :name (:forms outline))]
      {:added   (mapv (fn [f] {:name (:name f) :type (:type f) :line (:line f)})
                      named-forms)
       :removed []
       :changed []})

    ;; Deleted file — all forms are removed
    (nil? new-source)
    (let [outline (parse/file-outline old-source)
          named-forms (filter :name (:forms outline))]
      {:added   []
       :removed (mapv (fn [f] {:name (:name f) :type (:type f) :line (:line f)})
                      named-forms)
       :changed []})

    ;; Both exist — delegate to forms-diff
    :else
    (parse/forms-diff old-source new-source)))

(defn structurally-significant?
  "Check if a diff result contains any meaningful structural changes.

   Input:  diff — output of structural-diff
   Output: boolean"
  [diff]
  (boolean
   (and diff
        (or (seq (:added diff))
            (seq (:removed diff))
            (seq (:changed diff))))))

(m/=> structurally-significant?
      [:=> [:cat [:maybe Diff]] :boolean])

;; =============================================================================
;; Content Formatting
;; =============================================================================

(defn extract-changed-fn-names
  "Extract the set of all function names involved in a diff.

   Input:  diff — output of structural-diff
   Output: #{string ...}"
  [diff]
  (when diff
    (into #{}
          (comp (mapcat (fn [k] (get diff k)))
                (map :name)
                (filter some?))
          [:added :removed :changed])))

(m/=> extract-changed-fn-names
      [:=> [:cat [:maybe Diff]] [:maybe [:set :string]]])

(defn summarize-changes
  "Produce a human-readable summary of a structural diff.

   Input:  diff — output of structural-diff
   Output: string like \"+2 fns, -1 fn, ~3 modified\""
  [diff]
  (when diff
    (let [added   (count (:added diff))
          removed (count (:removed diff))
          changed (count (:changed diff))
          parts   (cond-> []
                    (pos? added)   (conj (str "+" added (if (= 1 added) " fn" " fns")))
                    (pos? removed) (conj (str "-" removed (if (= 1 removed) " fn" " fns")))
                    (pos? changed) (conj (str "~" changed " modified")))]
      (if (seq parts)
        (str/join ", " parts)
        "no structural changes"))))

(m/=> summarize-changes
      [:=> [:cat [:maybe Diff]] [:maybe :string]])

(defn provenance-tags
  "Generate tags for a provenance memory entry.

   Input:  file-path    — relative path of the file
           ns-name      — namespace name (may be nil)
           project-id   — project scope string
           session-date — ISO date string (e.g. \"2026-02-15\")
   Output: [tag-strings]"
  [file-path ns-name project-id session-date]
  (cond-> ["provenance" "structural-diff" "auto-kg"]
    project-id   (conj (str "project:" project-id))
    ns-name      (conj (str "ns:" ns-name))
    file-path    (conj (str "file:" file-path))
    session-date (conj (str "date:" session-date))))

(m/=> provenance-tags
      [:=> [:cat [:maybe :string] [:maybe :string] [:maybe :string] [:maybe :string]]
       [:vector :string]])

;; =============================================================================
;; Branch-Diff Provenance (pure)
;; =============================================================================

(defn branch-diff-provenance
  "Convert a yggdrasil merge diff to provenance-format entries.
   Pure function: diff -> provenance entries (IO sandwich maintained).

   Input:  diff — output from versioning/diff or merge-ling! {:diff ...}
           opts — {:ling-id str :branch-name kw :project-id str}
   Output: [{:content str :tags [str] :type :provenance}]"
  [diff {:keys [ling-id branch-name project-id]}]
  (when diff
    (let [session-date (str (java.time.LocalDate/now))
          base-tags (cond-> ["provenance" "branch-merge" "auto-kg"]
                      project-id  (conj (str "project:" project-id))
                      ling-id     (conj (str "ling:" ling-id))
                      branch-name (conj (str "branch:" (name branch-name)))
                      session-date (conj (str "date:" session-date)))
          content (str "## Branch Merge Provenance\n"
                       "**Branch:** " (when branch-name (name branch-name)) "\n"
                       "**Ling:** " (or ling-id "unknown") "\n"
                       "**Date:** " session-date "\n"
                       (when (map? diff)
                         (str "\n### Diff Summary\n"
                              (when-let [added (:added diff)]
                                (str "- Added: " (count added) " entries\n"))
                              (when-let [removed (:removed diff)]
                                (str "- Removed: " (count removed) " entries\n"))
                              (when-let [changed (:changed diff)]
                                (str "- Changed: " (count changed) " entries\n")))))]
      [{:content content
        :tags base-tags
        :type :provenance}])))

(defn format-provenance-content
  "Format a provenance note as markdown content.

   Input:  file-path — relative path of the file
           diff      — output of structural-diff
           ns-name   — namespace name (may be nil)
           git-sha   — short git commit hash
   Output: markdown string"
  [file-path diff ns-name git-sha]
  (let [summary (summarize-changes diff)
        fn-names (extract-changed-fn-names diff)
        lines (cond-> [(str "## File Provenance: " file-path)
                       (str "**Commit:** " git-sha)
                       (str "**Summary:** " summary)]
                ns-name
                (conj (str "**Namespace:** " ns-name))

                (seq (:added diff))
                (conj (str "\n### Added (" (count (:added diff)) ")")
                      (str/join "\n" (map #(str "- `" (:name %) "` (" (name (:type %)) ")") (:added diff))))

                (seq (:removed diff))
                (conj (str "\n### Removed (" (count (:removed diff)) ")")
                      (str/join "\n" (map #(str "- `" (:name %) "` (" (name (:type %)) ")") (:removed diff))))

                (seq (:changed diff))
                (conj (str "\n### Changed (" (count (:changed diff)) ")")
                      (str/join "\n" (map (fn [c]
                                            (let [delta (:complexity-delta c)
                                                  delta-str (when delta
                                                              (str " [nesting: " (if (pos? (:nesting-depth delta))
                                                                                   (str "+" (:nesting-depth delta))
                                                                                   (:nesting-depth delta))
                                                                   "]"))]
                                              (str "- `" (:name c) "` (" (name (:type c)) ")" delta-str)))
                                          (:changed diff))))

                (seq fn-names)
                (conj (str "\n**Functions involved:** " (str/join ", " (sort fn-names)))))]
    (str/join "\n" lines)))
