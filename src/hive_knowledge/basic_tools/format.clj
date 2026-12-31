;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.basic-tools.format
  "Pure formatting functions for intelligent code tool output.

   Zero IO — takes data maps, returns formatted strings.
   Used by basic-tools.smart to format enriched responses.

   Functions:
     format-outline-section     — compact outline appended after file content
     format-provenance-section  — recent changes timeline
     format-context-section     — related decisions/axioms summary
     format-file-brief          — one-line file summary from outline data
     format-grep-enrichment     — file context section for grep results
     format-glob-enrichment     — file metadata section for glob results
     format-code-search-results — numbered results with source attribution
     merge-and-rank             — deduplicate, score, sort multi-source results"
  (:require [clojure.string :as str]
            [malli.core :as m]))

;; =============================================================================
;; Scoring Weights
;; =============================================================================

(def ^:private weights
  "Source type scoring weights for merge-and-rank."
  {:semantic   1.0
   :symbol     0.8
   :structural 0.6
   :text       0.4
   :kg         0.5})

;; =============================================================================
;; Outline Formatting
;; =============================================================================

(defn format-outline-section
  "Format a file-outline map into a compact outline string.

   Input:  file-outline result from structural/core/outline
           {:ns str :forms [{:name :type :line :arglists :docstring ...}]
            :summary {:total-forms int :defn-count int ...}}
   Output: formatted outline string for appending after file content"
  [{:keys [ns forms summary]}]
  (let [named-forms (filter :name forms)
        lines (into [(str "Namespace: " (or ns "unknown"))
                     (str "Forms: " (:total-forms summary 0)
                          " (" (:defn-count summary 0) " defn, "
                          (:def-count summary 0) " def, "
                          (:protocol-count summary 0) " protocol)")
                     (when (pos? (:max-nesting summary 0))
                       (str "Max nesting: " (:max-nesting summary)))
                     ""]
                    (map (fn [{:keys [name type line arglists docstring]}]
                           (str "  L" line " " (clojure.core/name type) " " name
                                (when (seq arglists)
                                  (str " " (str/join " " (map str arglists))))
                                (when docstring
                                  (let [short (first (str/split-lines docstring))]
                                    (str " — " (subs short 0 (min 60 (count short))))))))
                         named-forms))]
    (str/join "\n" (remove nil? lines))))

;; =============================================================================
;; Provenance Formatting
;; =============================================================================

(defn format-provenance-section
  "Format provenance entries into a recent changes timeline.

   Input:  seq of provenance entry maps
           [{:id str :content str :date str :file str} ...]
   Output: formatted timeline string"
  [entries]
  (if (empty? entries)
    "No recent provenance data."
    (let [lines (mapv (fn [{:keys [date content file]}]
                        (let [summary (when content
                                        (let [lines (str/split-lines (str content))
                                              first-line (first lines)]
                                          (subs first-line 0 (min 80 (count first-line)))))]
                          (str (or date "?") " " (or summary "change recorded")
                               (when file (str " [" file "]")))))
                      (take 10 entries))]
      (str/join "\n" lines))))

;; =============================================================================
;; Context Formatting
;; =============================================================================

(defn format-context-section
  "Format KG nodes into a related decisions/axioms summary.

   Input:  seq of node maps [{:id str :content str :type kw :tags vec} ...]
   Output: formatted context string"
  [nodes]
  (if (empty? nodes)
    "No related context found."
    (let [grouped (group-by :type nodes)
          sections
          (for [[type entries] (sort-by #(str (key %)) grouped)]
            (str "  [" (if type (clojure.core/name type) "unknown") "]"
                 (str/join ""
                           (map (fn [{:keys [id content]}]
                                  (let [preview (when content
                                                  (let [s (str content)]
                                                    (subs s 0 (min 120 (count s)))))]
                                    (str "\n    " (or id "?") ": " (or preview ""))))
                                (take 5 entries)))))]
      (str/join "\n" sections))))

;; =============================================================================
;; File Brief (one-line summary for grep/glob enrichment)
;; =============================================================================

(defn format-file-brief
  "One-line summary of a file from its outline data.

   Input:  outline result from structural/core/outline
           {:ns str :forms [...] :summary {:total-forms int :defn-count int ...}}
   Output: string like 'ns: my.ns, 12 forms (3 defn, 2 def, 1 protocol)'"
  [{:keys [ns summary]}]
  (let [total  (:total-forms summary 0)
        parts  (cond-> []
                 (pos? (:defn-count summary 0))
                 (conj (str (:defn-count summary) " defn"))
                 (pos? (:def-count summary 0))
                 (conj (str (:def-count summary) " def"))
                 (pos? (:protocol-count summary 0))
                 (conj (str (:protocol-count summary) " protocol"))
                 (pos? (:record-count summary 0))
                 (conj (str (:record-count summary) " record"))
                 (pos? (:multi-count summary 0))
                 (conj (str (:multi-count summary) " defmulti")))]
    (str "ns: " (or ns "?")
         ", " total " forms"
         (when (seq parts) (str " (" (str/join ", " parts) ")")))))

(defn- format-kg-brief
  "Format KG entries as inline tags for a file enrichment line."
  [kg-entries]
  (when (seq kg-entries)
    (str/join ", "
              (map (fn [{:keys [type content]}]
                     (let [label (if type (clojure.core/name type) "note")
                           preview (when content
                                     (let [s (str content)]
                                       (subs s 0 (min 50 (count s)))))]
                       (str "[" label ": " (or preview "?") "]")))
                   (take 3 kg-entries)))))

;; =============================================================================
;; Grep Enrichment Formatting
;; =============================================================================

(defn format-grep-enrichment
  "Format file context section appended after basic grep output.

   Input:  seq of [{:file str :brief str :kg-entries [{:type :content}]}]
   Output: '=== File Context ===' section string, or nil if empty"
  [file-contexts]
  (when (seq file-contexts)
    (let [lines (mapv (fn [{:keys [file brief kg-entries]}]
                        (let [fname (last (str/split (str file) #"/"))
                              kg-str (format-kg-brief kg-entries)]
                          (str "  " fname " — " (or brief "?")
                               (when kg-str (str "\n    KG: " kg-str)))))
                      file-contexts)]
      (str "=== File Context ===\n" (str/join "\n" lines)))))

;; =============================================================================
;; Glob Enrichment Formatting
;; =============================================================================

(defn format-glob-enrichment
  "Format file metadata section appended after basic glob output.

   Input:  seq of [{:file str :brief str :kg-entries [{:type :content}]}]
   Output: '=== File Metadata ===' section string, or nil if empty"
  [file-contexts]
  (when (seq file-contexts)
    (let [lines (mapv (fn [{:keys [file brief kg-entries]}]
                        (let [fname (last (str/split (str file) #"/"))
                              kg-str (format-kg-brief kg-entries)]
                          (str "  " fname " — " (or brief "?")
                               (when kg-str (str ", KG: " kg-str)))))
                      file-contexts)]
      (str "=== File Metadata ===\n" (str/join "\n" lines)))))

;; =============================================================================
;; Code Search Result Formatting
;; =============================================================================

(defn format-code-search-results
  "Format merged ranked results into numbered output with source attribution.

   Input:  seq of result maps [{:id str :score float :source kw :preview str :file str :line int} ...]
   Output: formatted string with numbered results"
  [results]
  (if (empty? results)
    "No results found."
    (let [lines (map-indexed
                 (fn [i {:keys [id score final-score source preview file line]}]
                   (str (inc i) ". "
                        (when file (str file (when line (str ":" line)) " "))
                        (when id (str "[" id "] "))
                        (when source (str "(" (clojure.core/name source) " " (format "%.2f" (double (or final-score score))) ") "))
                        (or preview "")))
                 results)]
      (str/join "\n" lines))))

;; =============================================================================
;; Merge & Rank
;; =============================================================================

(defn merge-and-rank
  "Deduplicate, score, and sort results from multiple sources.

   Input:  source-map — {:semantic [...] :symbol [...] :structural [...] :text [...] :kg [...]}
           Each value is a seq of {:id str, :score float, ...extra-keys}
           limit — max results to return (default: 20)

   Output: sorted, deduplicated vec of result maps with :final-score and :source added"
  [source-map & [limit]]
  (let [limit (or limit 20)
        ;; Tag each result with its source and apply weight
        tagged (mapcat
                (fn [[source results]]
                  (map (fn [r]
                         (assoc r
                                :source source
                                :weighted-score (* (get weights source 0.5)
                                                   (or (:score r) 0.5))))
                       results))
                source-map)
        ;; Group by ID, merge scores (take max weighted score per ID)
        by-id (group-by :id tagged)
        merged (mapv
                (fn [[_id entries]]
                  (let [best (apply max-key :weighted-score entries)]
                    (assoc best
                           :final-score (reduce max 0 (map :weighted-score entries))
                           ;; Prefer source with highest weight
                           :source (:source best))))
                by-id)]
    (->> merged
         (sort-by :final-score >)
         (take limit)
         vec)))

(def ^:private Summary
  [:maybe [:map [:total-forms {:optional true} :int]
           [:defn-count {:optional true} :int]
           [:def-count {:optional true} :int]
           [:protocol-count {:optional true} :int]
           [:record-count {:optional true} :int]
           [:multi-count {:optional true} :int]
           [:max-nesting {:optional true} :int]]])

(def ^:private Outline
  [:map [:ns {:optional true} [:maybe :string]]
   [:forms {:optional true}
    [:maybe [:sequential [:map [:name {:optional true} [:maybe [:or :string :symbol]]]
                          [:type {:optional true} :keyword]
                          [:line {:optional true} [:maybe :int]]
                          [:arglists {:optional true} [:maybe [:sequential :any]]]
                          [:docstring {:optional true} [:maybe :string]]]]]]
   [:summary {:optional true} Summary]])

(def ^:private FileContext
  [:map [:file {:optional true} [:maybe :string]]
   [:brief {:optional true} [:maybe :string]]
   [:kg-entries {:optional true}
    [:maybe [:sequential [:map [:type {:optional true} [:maybe :keyword]]
                          [:content {:optional true} :any]]]]]])

(def ^:private RankedResult
  [:map [:id {:optional true} :any]
   [:score {:optional true} [:maybe number?]]
   [:final-score {:optional true} [:maybe number?]]
   [:source {:optional true} [:maybe :keyword]]
   [:preview {:optional true} [:maybe :string]]
   [:file {:optional true} [:maybe :string]]
   [:line {:optional true} [:maybe :int]]])

(m/=> format-outline-section [:=> [:cat Outline] :string])

(m/=> format-provenance-section
      [:=> [:cat [:maybe [:sequential [:map [:date {:optional true} [:maybe :string]]
                                       [:content {:optional true} :any]
                                       [:file {:optional true} [:maybe :string]]]]]]
       :string])

(m/=> format-context-section
      [:=> [:cat [:maybe [:sequential [:map [:id {:optional true} :any]
                                       [:content {:optional true} :any]
                                       [:type {:optional true} [:maybe :keyword]]]]]]
       :string])

(m/=> format-file-brief [:=> [:cat Outline] :string])

(m/=> format-grep-enrichment [:=> [:cat [:maybe [:sequential FileContext]]] [:maybe :string]])

(m/=> format-glob-enrichment [:=> [:cat [:maybe [:sequential FileContext]]] [:maybe :string]])

(m/=> format-code-search-results [:=> [:cat [:maybe [:sequential RankedResult]]] :string])

(m/=> merge-and-rank
      [:=> [:cat [:maybe [:map-of :keyword [:sequential [:map [:id :any] [:score {:optional true} [:maybe number?]]]]]]
            [:? [:maybe :int]]]
       [:vector [:map [:source :keyword] [:weighted-score number?] [:final-score number?]]]])
