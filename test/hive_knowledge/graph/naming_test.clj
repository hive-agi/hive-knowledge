;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.naming-test
  "Trifecta facet for graph.naming/shared-signal (the pure topical-signal
   ranker). name-candidate calls lookup/get-entry (host IO); it is contracted
   in src and falsified through its callers, not here."
  (:require [hive-schemas.coverage :as cov]
            [hive-schemas.test :as hst]
            [hive-knowledge.graph.naming :as naming]))

;; =============================================================================
;; Generator vocabulary
;; =============================================================================

(def ^:private signal-tokens
  ["layering" "stratified" "contracts" "malli" "kernel" "extract"])

(def ^:private GenEntry
  "Entries whose first content line draws from the shared vocabulary, so the
   min-shared-signal (>= 2 entries) threshold is reachable. Tags are mostly
   meta (bookkeeping) tags, mirroring real hive entries."
  [:map
   [:tags [:vector {:max 4} [:enum "agent:ling" "scope:project:x" "note"
                                   "convention" "catchup-priority" "layering"]]]
   [:content [:enum
              "Layering notes on stratified design and contracts"
              "Malli contracts at the kernel boundary"
              "Extract layering from the kernel"
              "Random unrelated bookkeeping entry"]]])

;; =============================================================================
;; Pure facet
;; =============================================================================

(hst/deftrifecta-from-schema shared-signal-law
  hive-knowledge.graph.naming/shared-signal
  {:in        [:vector {:max 6} GenEntry]
   :out       [:vector :string]
   :rel       (fn [entries out]
                ;; Oracle mirrors the impl: entry-signal takes non-meta tags
                ;; plus tokens (>= 4 chars, no stop words) of the first
                ;; content line; shared-signal keeps tokens seen in >=
                ;; min-shared-signal entries, ranked by frequency desc.
                (let [stop? #{"the" "and" "for" "with" "that" "this" "from"
                              "into" "not" "are" "was" "has" "have" "via"
                              "per" "use" "used" "uses" "when" "then" "than"
                              "but" "all" "any" "one" "two" "you" "your"
                              "its" "out" "new" "old" "see" "scope" "hive"
                              "note" "decision" "convention" "axiom" "principle"}
                      meta? (fn [t] (or (#{"catchup-priority" "permanent"
                                           "inviolable"
                                           "migrated-from-automemory" "axiom"
                                           "principle" "decision" "convention"
                                           "note" "snippet" "plan" "knowledge"
                                           "ingestion" "ephemeral" "short"
                                           "medium" "long"} t)
                                      (some #(clojure.string/starts-with? t %)
                                            ["agent:" "scope:" "kg:"])))
                      tok   (fn [e]
                              (let [tags (->> (:tags e)
                                              (map clojure.string/lower-case)
                                              (remove meta?))
                                    head (->> (clojure.string/split-lines
                                               (str (:content e)))
                                              (remove clojure.string/blank?)
                                              first)
                                    toks (->> (clojure.string/split
                                               (clojure.string/lower-case
                                                (str head))
                                               #"[^a-z0-9-]+")
                                              (remove clojure.string/blank?)
                                              (remove stop?)
                                              (filter #(>= (count %) 4)))]
                                (distinct (concat tags toks))))
                      freq  (frequencies (mapcat tok entries))
                      expected (->> freq
                                    (filter (fn [[_ n]] (>= n naming/min-shared-signal)))
                                    (map key)
                                    set)]
                  (and (= expected (set out))
                       ;; ranked by frequency, non-increasing
                       (or (empty? out)
                           (apply >= (map #(get freq % 0) out))))))
   :num-tests 100})

;; =============================================================================
;; Coverage gate
;; =============================================================================

(cov/deftest-contract-coverage naming-is-contracted
  {:paths  ["src/hive_knowledge/graph/naming.clj"]
   :exempt {}})
