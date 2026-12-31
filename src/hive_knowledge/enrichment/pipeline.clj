;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.enrichment.pipeline
  "Pure composition: takes collected L1+L2+L3 data, produces EnrichedContext.

   The most testable file — all data-in/data-out, zero IO, zero side effects.

   Pipeline steps:
   1. merge-and-deduplicate — combine fragments, remove duplicates
   2. rank-by-relevance    — score L3 entries by similarity to seed intent
   3. enforce-budget       — trim to token budget (axioms > decisions > conventions > snippets)
   4. extract-dispatch-refs — select kg_node_ids for ling context-reconstruct
   5. synthesize-summary   — generate structured briefing template
   6. assemble             — wrap into EnrichedContext ADT

   M3 (2026-04-26): exposes both the legacy `run-pipeline` (raw map → raw map)
   and `run-pipeline-cppb` (Result-threaded via CPPB macros). The CPPB form
   takes a single bundle map {:seed :l1 :l2 :l3} so it fits `defpipeline`'s
   single-seed-arg shape; promoters destructure what they need."
  (:require [hive-knowledge.enrichment.data :as data]
            [hive-cppb.core :as cppb]
            [hive-dsl.result :as r]
            [clojure.string :as str]
            [malli.core :as m]))

;; =============================================================================
;; Constants
;; =============================================================================

(def ^:const default-budget 5000)

(def ^:const max-kg-node-ids
  "Maximum number of kg-node-ids to include in dispatch context."
  15)

(def ^:const max-summary-entries
  "Maximum entries per category in summary."
  5)

;; =============================================================================
;; Schemas
;; =============================================================================

(def Entry
  "An L3 entry as the pipeline reads it: ranked by a numeric :score, sized
   and previewed from :id and :content."
  [:map
   [:id {:optional true} :any]
   [:content {:optional true} [:maybe :string]]
   [:type {:optional true} :any]
   [:score {:optional true} [:maybe number?]]])

(def ^:private Entries [:maybe [:sequential Entry]])

(def L1In
  "L1 facts as read: forms (deduplicated by name+ns, ranked by complexity)."
  [:maybe [:map
           [:forms {:optional true} [:maybe [:sequential :map]]]
           [:ns-graph {:optional true} [:maybe :map]]
           [:call-sites {:optional true} [:maybe [:sequential :any]]]
           [:file-count {:optional true} [:maybe :int]]]])

(def L2In
  "L2 relations as read: a node-id -> activation subgraph."
  [:maybe [:map
           [:subgraph {:optional true} [:maybe [:map-of :any number?]]]
           [:clusters {:optional true} [:maybe [:sequential :any]]]
           [:similar {:optional true} [:maybe [:sequential :any]]]]])

(def L3In
  "L3 context as read."
  [:maybe [:map
           [:axioms {:optional true} Entries]
           [:decisions {:optional true} Entries]
           [:conventions {:optional true} Entries]]])

(def Merged
  "The accumulator threaded through steps 1-5."
  [:map [:l1 L1In] [:l2 L2In] [:l3 L3In]])

(def SeedIn
  "The seed as the pipeline reads it (query for the title, budget)."
  [:maybe [:map
           [:query {:optional true} :any]
           [:budget {:optional true} [:maybe :int]]]])

(def MergedWithRefs
  "Merged after step 4."
  [:map [:l1 L1In] [:l2 L2In] [:l3 L3In] [:kg-node-ids [:vector :any]]])

(def ^:private MergedForSummary
  "Merged as step 5 reads it (dispatch refs optional)."
  [:map [:l1 L1In] [:l2 L2In] [:l3 L3In]
   [:kg-node-ids {:optional true} [:maybe [:sequential :any]]]])

(def MergedWithSummary
  "Merged after step 5."
  [:map [:l1 L1In] [:l2 L2In] [:l3 L3In] [:summary :string]])

;; =============================================================================
;; Step 1: Merge and Deduplicate
;; =============================================================================

(defn- deduplicate-by
  "Deduplicate a seq of maps by key-fn, keeping first occurrence."
  [key-fn coll]
  (->> coll
       (reduce (fn [{:keys [seen acc]} item]
                 (let [k (key-fn item)]
                   (if (seen k)
                     {:seen seen :acc acc}
                     {:seen (conj seen k) :acc (conj acc item)})))
               {:seen #{} :acc []})
       :acc))

(defn merge-and-deduplicate
  "Merge L1+L2+L3 data, removing duplicate forms and entries."
  [l1 l2 l3]
  (let [;; Deduplicate L1 forms by [name ns]
        deduped-forms (deduplicate-by
                       (fn [f] [(str (:name f)) (str (:ns f))])
                       (:forms l1))
        ;; Deduplicate L3 entries by :id
        deduped-decisions   (deduplicate-by :id (:decisions l3))
        deduped-conventions (deduplicate-by :id (:conventions l3))
        deduped-axioms      (deduplicate-by :id (:axioms l3))]
    {:l1 (assoc l1 :forms deduped-forms)
     :l2 l2
     :l3 (assoc l3
                :decisions deduped-decisions
                :conventions deduped-conventions
                :axioms deduped-axioms)}))

(m/=> merge-and-deduplicate [:=> [:cat L1In L2In L3In] Merged])

;; =============================================================================
;; Step 2: Rank by Relevance
;; =============================================================================

(defn rank-by-relevance
  "Re-rank L3 entries by combined score (existing :score + subgraph presence).
   Entries already scored by context promoter; this is a final pass."
  [{:keys [l2 l3] :as merged} _seed]
  (let [subgraph (:subgraph l2)
        boost-fn (fn [entry]
                   (let [existing (or (:score entry) 0.0)
                         sg-boost (if (get subgraph (:id entry)) 0.2 0.0)]
                     (assoc entry :score (+ existing sg-boost))))
        rank-cat (fn [entries]
                   (->> entries
                        (map boost-fn)
                        (sort-by :score >)
                        vec))]
    (assoc merged
           :l3 (-> l3
                   (update :decisions rank-cat)
                   (update :conventions rank-cat)
                   (update :axioms rank-cat)))))

(m/=> rank-by-relevance [:=> [:cat Merged :any] Merged])

;; =============================================================================
;; Step 3: Enforce Budget
;; =============================================================================

(defn- entry-size
  "Estimate character size of an entry for budget tracking."
  [entry]
  (+ (count (str (:content entry "")))
     (count (str (:id entry "")))
     20)) ; overhead for tags, type, etc.

(defn- trim-category
  "Trim a category to fit within remaining budget.
   Returns [trimmed-entries remaining-budget]."
  [entries budget max-entries _max-entry-chars]
  (loop [remaining entries
         acc       []
         left      budget]
    (if (or (empty? remaining) (zero? left) (>= (count acc) max-entries))
      [acc left]
      (let [entry (first remaining)
            size  (entry-size entry)]
        (if (> size left)
          ;; Truncate content to fit
          (let [available (max 100 (- left 50))
                truncated (update entry :content
                                  (fn [c]
                                    (if (and (string? c) (> (count c) available))
                                      (str (subs c 0 available) "...")
                                      c)))]
            [(conj acc truncated) 0])
          (recur (rest remaining) (conj acc entry) (- left size)))))))

(defn enforce-budget
  "Trim L3 entries to fit within token budget.
   Priority order: axioms > decisions > conventions.
   Exemplars are free (file paths only)."
  [{:keys [l3] :as merged} budget]
  (let [total-budget (or budget default-budget)
        ;; Reserve 30% for axioms, 35% for decisions, 35% for conventions
        axiom-budget      (long (* total-budget 0.30))
        decision-budget   (long (* total-budget 0.35))
        convention-budget (long (* total-budget 0.35))

        [trimmed-axioms ax-left]      (trim-category (:axioms l3) axiom-budget 5 500)
        [trimmed-decisions dec-left]   (trim-category (:decisions l3)
                                                      (+ decision-budget ax-left) 10 500)
        [trimmed-conventions _]        (trim-category (:conventions l3)
                                                      (+ convention-budget dec-left) 10 500)]
    (assoc merged
           :l3 (assoc l3
                      :axioms trimmed-axioms
                      :decisions trimmed-decisions
                      :conventions trimmed-conventions))))

(m/=> enforce-budget [:=> [:cat Merged [:maybe :int]] Merged])

;; =============================================================================
;; Step 4: Extract Dispatch Refs
;; =============================================================================

(defn extract-dispatch-refs
  "Select kg_node_ids for ling context-reconstruct dispatch.
   Picks: top activated nodes + high-scoring L3 entry IDs."
  [{:keys [l2 l3] :as merged}]
  (let [;; Top activated nodes from subgraph
        activated-ids (->> (:subgraph l2)
                           (sort-by val >)
                           (take 10)
                           (map key))
        ;; High-scoring L3 entry IDs
        l3-ids (->> (data/l3-all-entries l3)
                    (keep :id)
                    (take 5))
        ;; Combine and deduplicate
        all-ids (->> (concat activated-ids l3-ids)
                     distinct
                     (take max-kg-node-ids)
                     vec)]
    (assoc merged :kg-node-ids all-ids)))

(m/=> extract-dispatch-refs [:=> [:cat Merged] MergedWithRefs])

;; =============================================================================
;; Step 5: Synthesize Summary
;; =============================================================================

(defn- format-form-summary
  "Format a structural form for summary display."
  [form]
  (let [name (:name form)
        type (:type form)
        ns   (:ns form)
        complexity (get-in form [:complexity :total])]
    (str (when ns (str ns "/"))
         name
         (when type (str " (" type ")"))
         (when complexity (str " [complexity:" complexity "]")))))

(defn- format-entry-summary
  "Format an L3 entry for summary display."
  [entry]
  (let [content (str (:content entry ""))
        preview (if (> (count content) 120)
                  (str (subs content 0 120) "...")
                  content)]
    (str "[" (or (:type entry) "?") "] " preview)))

(defn synthesize-summary
  "Generate a structured briefing from merged data."
  [{:keys [l1 l2 l3 kg-node-ids] :as merged} seed]
  (let [sections
        (cond-> []
          ;; Structural overview
          true
          (conj (str "## Structural Analysis\n"
                     "Files: " (:file-count l1 0)
                     ", Forms: " (count (:forms l1))
                     ", NS entries: " (count (:ns-graph l1))
                     ", Call-sites: " (count (:call-sites l1))))

          ;; Top forms
          (seq (:forms l1))
          (conj (str "### Key Forms\n"
                     (->> (:forms l1)
                          (sort-by #(get-in % [:complexity :total] 0) >)
                          (take max-summary-entries)
                          (map #(str "- " (format-form-summary %)))
                          (str/join "\n"))))

          ;; Graph activation
          (seq (:subgraph l2))
          (conj (str "## Graph Activation\n"
                     "Activated nodes: " (count (:subgraph l2))
                     ", Clusters: " (count (:clusters l2))
                     ", Similar: " (count (:similar l2))))

          ;; L3 Context
          (seq (data/l3-all-entries l3))
          (conj (str "## KG Context\n"
                     "Axioms: " (count (:axioms l3))
                     ", Decisions: " (count (:decisions l3))
                     ", Conventions: " (count (:conventions l3))
                     (when (seq (:axioms l3))
                       (str "\n### Axioms\n"
                            (->> (:axioms l3)
                                 (take 3)
                                 (map #(str "- " (format-entry-summary %)))
                                 (str/join "\n"))))
                     (when (seq (:decisions l3))
                       (str "\n### Decisions\n"
                            (->> (:decisions l3)
                                 (take 3)
                                 (map #(str "- " (format-entry-summary %)))
                                 (str/join "\n"))))))

          ;; Dispatch refs
          (seq kg-node-ids)
          (conj (str "## Dispatch\n"
                     "kg-node-ids: " (count kg-node-ids))))]

    (assoc merged
           :summary (str "# Enrichment: " (:query seed) "\n\n"
                         (str/join "\n\n" sections)))))

(m/=> synthesize-summary [:=> [:cat MergedForSummary SeedIn] MergedWithSummary])

;; =============================================================================
;; Step 6: Assemble
;; =============================================================================

(defn assemble
  "Wrap merged data into EnrichedContext ADT."
  [{:keys [l1 l2 l3 kg-node-ids summary] :as _merged} seed]
  (data/make-enriched-context
   {:seed        seed
    :l1          l1
    :l2          l2
    :l3          l3
    :kg-node-ids (or kg-node-ids [])
    :ctx-refs    {} ; populated by envelope after ctx-store
    :summary     (or summary "")}))

(m/=> assemble [:=> [:cat [:map [:l1 {:optional true} :any] [:l2 {:optional true} :any] [:l3 {:optional true} :any]
                               [:kg-node-ids {:optional true} [:maybe [:sequential :any]]]
                               [:summary {:optional true} [:maybe :string]]]
                         :any]
                data/EnrichedContext])

;; =============================================================================
;; Pipeline Entry Point
;; =============================================================================

(defn run-pipeline
  "Pure composition: L1+L2+L3 → EnrichedContext.

   Steps:
   1. merge-and-deduplicate
   2. rank-by-relevance
   3. enforce-budget
   4. extract-dispatch-refs
   5. synthesize-summary
   6. assemble

   Input:  seed, l1 (L1Facts), l2 (L2Relations), l3 (L3Context)
   Output: EnrichedContext ADT

   Legacy raw-map signature; preserved for callers in envelope.clj and tests.
   See `run-pipeline-cppb` for the Result-threaded CPPB-shaped variant."
  [seed l1 l2 l3]
  (-> (merge-and-deduplicate l1 l2 l3)
      (rank-by-relevance seed)
      (enforce-budget (:budget seed))
      (extract-dispatch-refs)
      (synthesize-summary seed)
      (assemble seed)))

(m/=> run-pipeline [:=> [:cat SeedIn L1In L2In L3In] data/EnrichedContext])

;; =============================================================================
;; CPPB-shaped Pipeline (M3 — origin site validation)
;; =============================================================================
;;
;; The 6 pipeline steps are PROMOTERS in CPPB terms (pure data → data). The
;; bundle {:seed :l1 :l2 :l3} is the "collected" accumulator that flows in.
;;
;; MISFIT NOTE: each promoter needs the seed (and one needs the budget). The
;; CPPB single-arg `(promoter data)` contract forces us to either:
;;   (a) carry seed inside the accumulator and destructure (the route taken
;;       here — the bundle keeps :seed alongside :l1 :l2 :l3), OR
;;   (b) close over seed via partial at pipeline-build time (clumsy).
;; Option (a) works but means promoters are coupled to the bundle shape, not
;; truly composable across pipelines. Documented in M3 findings.

(defn ^:private bundle-seed [bundle] (r/ok (:seed bundle)))
(defn ^:private bundle-l1   [bundle] (r/ok (:l1 bundle)))
(defn ^:private bundle-l2   [bundle] (r/ok (:l2 bundle)))
(defn ^:private bundle-l3   [bundle] (r/ok (:l3 bundle)))

(def ^:private Bundle [:maybe [:map [:seed {:optional true} :any] [:l1 {:optional true} :any]
                               [:l2 {:optional true} :any] [:l3 {:optional true} :any]]])
(m/=> bundle-seed [:=> [:cat Bundle] [:map [:ok :any]]])
(m/=> bundle-l1 [:=> [:cat Bundle] [:map [:ok :any]]])
(m/=> bundle-l2 [:=> [:cat Bundle] [:map [:ok :any]]])
(m/=> bundle-l3 [:=> [:cat Bundle] [:map [:ok :any]]])

(cppb/defpromoter merge-and-deduplicate-p
  "CPPB promoter wrapping `merge-and-deduplicate`. Drains :l1/:l2/:l3 from the
   accumulator into a merged map under :merged, preserving :seed for later
   promoters."
  [{:keys [bundle-seed bundle-l1 bundle-l2 bundle-l3] :as acc}]
  (r/ok (assoc acc :merged (merge-and-deduplicate bundle-l1 bundle-l2 bundle-l3)
               :seed bundle-seed)))

(cppb/defpromoter rank-by-relevance-p
  "CPPB promoter wrapping `rank-by-relevance`. Reads :merged + :seed."
  [{:keys [merged seed] :as acc}]
  (r/ok (assoc acc :merged (rank-by-relevance merged seed))))

(cppb/defpromoter enforce-budget-p
  "CPPB promoter wrapping `enforce-budget`. Reads :merged + (:budget seed)."
  [{:keys [merged seed] :as acc}]
  (r/ok (assoc acc :merged (enforce-budget merged (:budget seed)))))

(cppb/defpromoter extract-dispatch-refs-p
  "CPPB promoter wrapping `extract-dispatch-refs`. Reads :merged."
  [{:keys [merged] :as acc}]
  (r/ok (assoc acc :merged (extract-dispatch-refs merged))))

(cppb/defpromoter synthesize-summary-p
  "CPPB promoter wrapping `synthesize-summary`. Reads :merged + :seed."
  [{:keys [merged seed] :as acc}]
  (r/ok (assoc acc :merged (synthesize-summary merged seed))))

(cppb/defpromoter assemble-p
  "CPPB promoter wrapping `assemble`. Reads :merged + :seed.
   Replaces accumulator with the EnrichedContext ADT."
  [{:keys [merged seed]}]
  (r/ok (assemble merged seed)))

(cppb/defpipeline run-pipeline-cppb
  [_bundle]
  :doc "CPPB-shaped pipeline: bundle {:seed :l1 :l2 :l3} → Result<EnrichedContext>.

  Collectors are trivial accessors that lift the pre-collected bundle slots
  into Result; the work happens entirely in the promoters chain. Returns a
  hive-dsl Result; first error short-circuits."
  :collectors [bundle-seed bundle-l1 bundle-l2 bundle-l3]
  :promoters  [merge-and-deduplicate-p
               rank-by-relevance-p
               enforce-budget-p
               extract-dispatch-refs-p
               synthesize-summary-p
               assemble-p])

(defn run-pipeline-result
  "Convenience: legacy 4-arg call surface that returns a Result.
   Builds the bundle then delegates to `run-pipeline-cppb`."
  [seed l1 l2 l3]
  (run-pipeline-cppb {:seed seed :l1 l1 :l2 l2 :l3 l3}))

(m/=> run-pipeline-result [:=> [:cat SeedIn L1In L2In L3In]
                           [:or [:map [:ok data/EnrichedContext]] [:map [:error :any]]]])
