;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.agent.context
  "Domain keyword extraction from task descriptions.

   extract-domain-keywords pulls namespace references, kebab-case
   identifiers and significant words out of free text, ordered by signal
   strength. Consumed by hive-knowledge.enrichment.promoters.context."
  (:require [clojure.string :as str]
            [malli.core :as m]))

;; =============================================================================
;; Task Parsing: Extract Domain Keywords
;; =============================================================================

(def ^:private stop-words
  "Common words to filter from task descriptions."
  #{"the" "a" "an" "in" "on" "at" "to" "for" "of" "and" "or" "but" "is" "are"
    "was" "were" "be" "been" "being" "have" "has" "had" "do" "does" "did"
    "will" "would" "could" "should" "may" "might" "shall" "can"
    "this" "that" "these" "those" "it" "its" "they" "them" "their"
    "with" "from" "by" "as" "not" "no" "if" "then" "else" "when"
    "what" "which" "who" "how" "all" "each" "every" "any" "some"
    "into" "about" "up" "out" "also" "just" "more" "so" "than"
    "very" "too" "here" "there" "now" "new" "add" "use" "make"
    "get" "set" "need" "want" "file" "code" "implement" "create" "update"})

(defn- extract-namespace-refs
  "Extract Clojure namespace-like references from text.
   Matches patterns like 'hive-mcp.foo.bar' or 'my.namespace'."
  [text]
  (->> (re-seq #"[a-z][a-z0-9-]*(?:\.[a-z][a-z0-9-]*)+" text)
       (distinct)
       vec))

(defn- extract-kebab-identifiers
  "Extract kebab-case identifiers (likely function/var names) from text.
   Matches patterns like 'resolve-seeds' or 'cross-pollination-score'."
  [text]
  (->> (re-seq #"[a-z][a-z0-9]*(?:-[a-z0-9]+)+" text)
       (remove #(contains? stop-words %))
       (distinct)
       vec))

(defn- extract-significant-words
  "Extract significant standalone words (>3 chars, not stop words)."
  [text]
  (->> (str/split text #"[^a-z0-9-]+")
       (remove str/blank?)
       (remove #(< (count %) 4))
       (remove #(contains? stop-words %))
       (distinct)
       vec))

(defn extract-domain-keywords
  "Extract meaningful domain keywords from a task description.

   Analyzes text for three tiers of keywords:
   1. Namespace references (highest signal): 'hive-mcp.knowledge-graph.queries'
   2. Kebab-case identifiers: 'cross-pollination-score', 'resolve-seeds'
   3. Significant words (>3 chars, non-stop): 'traversal', 'enrichment'

   Arguments:
     task - Task description string

   Returns:
     Vector of keyword strings (max 20), ordered by signal strength."
  [task]
  (when (seq task)
    (let [lower (str/lower-case task)
          ns-refs   (extract-namespace-refs lower)
          kebab-ids (extract-kebab-identifiers lower)
          words     (extract-significant-words lower)]
      (->> (concat ns-refs kebab-ids words)
           (distinct)
           (take 20)
           vec))))

(m/=> extract-domain-keywords
      [:=> [:cat [:maybe :string]] [:maybe [:vector {:max 20} :string]]])
