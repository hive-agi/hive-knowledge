(ns hive-knowledge.agent.budget
  "Token budget estimation and allocation for context injection.

   Provides truncation and priority-based allocation for ling catchup,
   unified context entries, and SDK lifecycle phase compression.
   
   Contains context intelligence algorithms extracted from
   hive-mcp."
  (:require [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file contains context intelligence algorithms developed for the
;; hive-mcp swarm orchestration system. 
;; See LICENSE.

;; =============================================================================
;; Constants
;; =============================================================================

(def ^:const default-total-budget
  "Default token budget for task context augmentation."
  4000)

(def ^:private ^:const chars-per-token
  "Approximate characters per token (GPT/Claude heuristic)."
  4)

;; =============================================================================
;; Core helpers — Registry keys: :cb/a (estimate), :cb/b (truncate)
;; =============================================================================

(defn estimate-tokens
  "Estimate token count from a string (chars / 4 heuristic).
   Registry key: :cb/a"
  [text]
  (if (and text (pos? (count text)))
    (long (Math/ceil (/ (double (count text)) chars-per-token)))
    0))

(defn truncate-to-budget
  "Truncate text to fit within a token budget.
   Returns {:content, :tokens, :truncated?}.
   Registry key: :cb/b"
  [text token-budget]
  (let [text (or text "")
        max-chars (* (long token-budget) chars-per-token)
        original-len (count text)]
    (if (<= original-len max-chars)
      {:content text
       :tokens (estimate-tokens text)
       :truncated? false}
      {:content (subs text 0 max-chars)
       :tokens token-budget
       :truncated? true})))

;; =============================================================================
;; Priority-based allocation helpers (private)
;; =============================================================================

(defn- allocate-sections
  "Allocate a token budget across ordered sections.
   Each section is [key text]. Higher-priority sections (earlier) get budget first.
   Returns a map of key->truncated-text plus :metadata."
  [sections total-budget]
  (loop [remaining total-budget
         sections sections
         result {}]
    (if (or (empty? sections) (<= remaining 0))
      (let [used (- total-budget (max remaining 0))]
        (-> (into result (map (fn [[k _]] [k (get result k "")]) sections))
            (assoc :metadata {:total-budget total-budget
                              :total-tokens used
                              :remaining (max remaining 0)})))
      (let [[k text] (first sections)
            tokens-needed (estimate-tokens text)]
        (if (<= tokens-needed remaining)
          (recur (- remaining tokens-needed)
                 (rest sections)
                 (assoc result k text))
          (let [{:keys [content tokens]} (truncate-to-budget text remaining)]
            (recur (- remaining tokens)
                   (rest sections)
                   (assoc result k content))))))))

;; =============================================================================
;; Ling context allocation — Registry key: :cb/c
;; =============================================================================

(defn allocate-ling-context
  "Allocate token budget across ling catchup sections.
   Priority order: preset > axioms > context > history.
   Input:  {:total-budget N :preset s :axioms s :context s :history s}
   Output: Same keys with truncated strings + :metadata.
   Registry key: :cb/c"
  [{:keys [total-budget preset axioms context history]}]
  (allocate-sections
   [[:preset  (or preset "")]
    [:axioms  (or axioms "")]
    [:context (or context "")]
    [:history (or history "")]]
   total-budget))

;; =============================================================================
;; Unified entry-level allocation — Registry key: :cb/e
;; =============================================================================

(defn- entry-tokens
  "Estimate tokens for a single entry (uses :content or pr-str)."
  [entry]
  (estimate-tokens (or (:content entry) (pr-str entry))))

(defn- take-within-budget
  "Take entries from coll until budget is exhausted. Returns [selected tokens-used]."
  [entries budget]
  (loop [remaining budget
         entries entries
         selected []]
    (if (or (empty? entries) (<= remaining 0))
      [selected (- budget (max remaining 0))]
      (let [e (first entries)
            t (entry-tokens e)]
        (if (<= t remaining)
          (recur (- remaining t) (rest entries) (conj selected e))
          ;; Don't split an entry — stop here
          [selected (- budget (max remaining 0))])))))

(defn allocate-unified-entries
  "Allocate token budget across entry vectors for unified context.
   Priority: conventions > decisions > snippets > domain.
   Input:  {:total-budget N :conventions [...] :decisions [...] :snippets [...] :domain [...]}
   Output: Same keys with trimmed vectors + :budget-used :budget-remaining :metadata.
   Registry key: :cb/e"
  [{:keys [total-budget conventions decisions snippets domain]}]
  (let [budget total-budget
        [conv-sel conv-used]   (take-within-budget (or conventions []) budget)
        [dec-sel dec-used]     (take-within-budget (or decisions []) (- budget conv-used))
        [snip-sel snip-used]   (take-within-budget (or snippets []) (- budget conv-used dec-used))
        [dom-sel dom-used]     (take-within-budget (or domain []) (- budget conv-used dec-used snip-used))
        total-used (+ conv-used dec-used snip-used dom-used)]
    {:conventions      conv-sel
     :decisions        dec-sel
     :snippets         snip-sel
     :domain           dom-sel
     :budget-used      total-used
     :budget-remaining (- budget total-used)
     :metadata         {:total-budget budget
                        :total-tokens total-used
                        :remaining    (- budget total-used)
                        :counts       {:conventions (count conv-sel)
                                       :decisions   (count dec-sel)
                                       :snippets    (count snip-sel)
                                       :domain      (count dom-sel)}}}))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Truncated
  [:map [:content :string] [:tokens [:int {:min 0}]] [:truncated? :boolean]])

(def AllocMetadata
  [:map [:total-budget :int] [:total-tokens :int] [:remaining [:int {:min 0}]]])

(def LingContextIn
  [:map
   [:total-budget :int]
   [:preset {:optional true} [:maybe :string]]
   [:axioms {:optional true} [:maybe :string]]
   [:context {:optional true} [:maybe :string]]
   [:history {:optional true} [:maybe :string]]])

(def LingContextOut
  [:map
   [:preset :string] [:axioms :string] [:context :string] [:history :string]
   [:metadata AllocMetadata]])

(def UnifiedIn
  [:map
   [:total-budget :int]
   [:conventions {:optional true} [:maybe [:sequential :any]]]
   [:decisions {:optional true} [:maybe [:sequential :any]]]
   [:snippets {:optional true} [:maybe [:sequential :any]]]
   [:domain {:optional true} [:maybe [:sequential :any]]]])

(def UnifiedOut
  [:map
   [:conventions [:vector :any]] [:decisions [:vector :any]]
   [:snippets [:vector :any]] [:domain [:vector :any]]
   [:budget-used :int] [:budget-remaining :int]
   [:metadata [:map [:total-budget :int] [:total-tokens :int] [:remaining :int]
               [:counts [:map-of :keyword [:int {:min 0}]]]]]])

(m/=> estimate-tokens [:=> [:cat [:maybe :string]] [:int {:min 0}]])
(m/=> truncate-to-budget [:=> [:cat [:maybe :string] [:int {:min 0}]] Truncated])
(m/=> allocate-ling-context [:=> [:cat LingContextIn] LingContextOut])
(m/=> allocate-unified-entries [:=> [:cat UnifiedIn] UnifiedOut])
