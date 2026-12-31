;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.enrichment.promoters.context
  "L2→L3 promotion: query KG memory for context relevant to seed + L2 subgraph.

   IO boundary: queries Chroma memory store and KG edges.
   Returns L3Context ADT.

   Reuses:
     agent.context/extract-domain-keywords
     :kd/rank      (digest/rank-nodes)"
  (:require [hive-knowledge.enrichment.data :as data]
            [hive-dsl.result :as r]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [clojure.set]
            [hive-knowledge.host.degrade :as degrade]
            [malli.core :as m]))

;; =============================================================================
;; Requiring-Resolve Helpers
;; =============================================================================

(defn- resolve-api!
  "Resolve a symbol via requiring-resolve. Returns Result."
  [sym]
  (if-let [v (r/guard Exception nil (requiring-resolve sym))]
    (r/ok v)
    (r/err :ns/dependency-unavailable {:symbol sym})))

;; =============================================================================
;; Memory Queries (IO)
;; =============================================================================

(defn- query-entries-by-type
  "Query the host memory store (hive-mcp.vectordb.facade) for entries of a
   specific type, scoped by project. Returns vec of entry maps; [] when the
   facade is absent or the query failed, and that miss is counted."
  [entry-type project-id limit]
  (if-let [query-fn (:ok (resolve-api! 'hive-mcp.vectordb.facade/query-entries))]
    (try
      (vec (or (query-fn :type (name entry-type) :project-id project-id :limit limit) []))
      (catch Exception e
        (degrade/record! :memory/query-failed {:message (ex-message e)})
        []))
    (do (degrade/record! :memory/facade) [])))

;; =============================================================================
;; Relevance Scoring (Pure)
;; =============================================================================

(defn- keyword-overlap-score
  "Score an entry by keyword overlap with query keywords.
   Returns float in [0, 1]."
  [entry keywords]
  (if (empty? keywords)
    0.0
    (let [kw-set    (set (map str/lower-case keywords))
          tag-set   (set (map str/lower-case (or (:tags entry) [])))
          content   (str/lower-case (or (:content entry) ""))
          tag-hits  (count (clojure.set/intersection tag-set kw-set))
          word-hits (count (filter #(str/includes? content %) kw-set))
          total     (+ (* 2.0 tag-hits) (* 1.0 (min word-hits 5)))]
      (min 1.0 (/ total (max 1.0 (* 2.0 (count kw-set))))))))

(defn- score-by-subgraph
  "Score an entry by whether its ID appears in the L2 subgraph.
   Returns the activation score, or 0.0 if absent."
  [entry subgraph]
  (get subgraph (:id entry) 0.0))

(defn- rank-entries
  "Rank entries by combined keyword + subgraph relevance."
  [entries keywords subgraph]
  (->> entries
       (map (fn [entry]
              (let [kw-score (keyword-overlap-score entry keywords)
                    sg-score (score-by-subgraph entry subgraph)
                    combined (+ (* 0.6 kw-score) (* 0.4 sg-score))]
                (assoc entry :score combined))))
       (sort-by :score >)
       vec))

;; =============================================================================
;; Exemplar Discovery
;; =============================================================================

(defn- find-exemplars
  "Find L1 forms that already implement patterns mentioned in L3 entries.
   Simple heuristic: match form names/ns against entry content keywords."
  [l1-forms l3-entries]
  (let [;; Extract key terms from L3 entries
        terms (->> l3-entries
                   (mapcat :tags)
                   (map str/lower-case)
                   set)]
    (when (seq terms)
      (->> (:forms l1-forms)
           (filter (fn [form]
                     (let [name-lower (str/lower-case (str (:name form)))]
                       (some #(str/includes? name-lower %) terms))))
           (take 5)
           (mapv (fn [form]
                   {:file  (:file form)
                    :forms [(:name form)]
                    :reason "Name matches L3 context tags"}))))))

;; =============================================================================
;; Public API
;; =============================================================================

(defn promote-to-l3
  "Query KG memory for L3 context relevant to seed + L2 subgraph.

   Pipeline:
   1. Extract domain keywords from seed query
   2. Query decisions, conventions, axioms from Chroma
   3. Rank by keyword overlap + subgraph presence
   4. Find exemplar files from L1 forms
   5. Assemble L3Context

   Input:
     seed        — Seed map with :query, :scope, :project-id
     l1-facts    — L1Facts for exemplar discovery
     l2-relations — L2Relations for subgraph-based ranking

   Output: L3Context ADT"
  [seed l1-facts l2-relations]
  (let [query      (:query seed)
        project-id (or (:project-id seed) (:scope seed))
        subgraph   (:subgraph l2-relations)

        ;; Step 1: Extract keywords
        extract-kw (:ok (resolve-api! 'hive-knowledge.agent.context/extract-domain-keywords))
        keywords   (if extract-kw
                     (or (extract-kw query) [])
                     (str/split (str/lower-case query) #"\s+"))

        ;; Step 2: Query by type
        limit     15
        decisions   (query-entries-by-type :decision project-id limit)
        conventions (query-entries-by-type :convention project-id limit)
        axioms      (query-entries-by-type :axiom project-id limit)

        ;; Step 3: Rank by relevance
        ranked-decisions   (rank-entries decisions keywords subgraph)
        ranked-conventions (rank-entries conventions keywords subgraph)
        ranked-axioms      (rank-entries axioms keywords subgraph)

        ;; Filter low-relevance entries
        min-score 0.05
        top-decisions   (vec (take 10 (filter #(> (:score %) min-score) ranked-decisions)))
        top-conventions (vec (take 10 (filter #(> (:score %) min-score) ranked-conventions)))
        top-axioms      (vec (take 5  (filter #(> (:score %) min-score) ranked-axioms)))

        ;; Step 4: Exemplars
        all-l3 (concat top-axioms top-decisions top-conventions)
        exemplars (find-exemplars l1-facts {:forms (:forms l1-facts) :tags (mapcat :tags all-l3)})]

    (log/debug "context promoter:" (count top-decisions) "decisions,"
               (count top-conventions) "conventions,"
               (count top-axioms) "axioms,"
               (count (or exemplars [])) "exemplars")

    (data/make-l3-context
     {:decisions   top-decisions
      :conventions top-conventions
      :axioms      top-axioms
      :exemplars   (or exemplars [])})))

(m/=> promote-to-l3 [:=> [:cat :any :any :any] data/L3Context])
