;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.memory.smart-search
  "Smart memory search enrichment — `:after` interceptor for `:memory/search`.

   Enriches vanilla vector search results with:
   1. Concept/tag extraction from query text
   2. Tag-based Datahike queries (AND-intersection, zero embedding cost)
   3. KG neighbor traversal from top hits (structural edges only)
   4. Merge, deduplicate, re-rank

   Follows the Super-Powering Basic Tools axiom:
   'Agents don't need new tools — they need existing tools enriched
    with structural context.'

   Hook: append-interceptor! on :memory/search event.
   OCP: hive-mcp unchanged — enrichment injected from hive-knowledge addon.

   SOLID-S: Single Responsibility — search enrichment only.
   SOLID-O: Open for extension via additional enrichment strategies."
  (:require [clojure.string :as str]
            [clojure.set :as cset]
            [hive-weave.parallel :as wp]
            [taoensso.timbre :as log]
            [hive-dsl.result :as r :refer [rescue]]
            [hive-help.core :as help]
            [hive-knowledge.memory.kgmem :as kgmem]
            [hive-knowledge.memory.logic-search :as ls]
            [hive-knowledge.memory.config :as memcfg]
            [hive-knowledge.memory.relevance-floor :as floor]
            [hive-knowledge.memory.suppression :as sup]
            [hive-knowledge.memory.search-tags :as search-tags]
            [hive-knowledge.memory.usage-rerank :as usage-rerank]
            [hive.events :as ev]
            [hive-dsl.resolve :refer [try-resolve]]))

;; =============================================================================
;; Lazy Resolution (avoid circular deps)
;; =============================================================================

(defn- try-invoke
  "Invoke a requiring-resolved function, returning fallback on failure."
  [sym fallback & args]
  (if-let [f (try-resolve sym)]
    (try
      (apply f args)
      (catch Exception e
        (log/debug "smart-search try-invoke failed" sym (ex-message e))
        fallback))
    fallback))

;; =============================================================================
;; Concept Extraction
;; =============================================================================

;; =============================================================================
;; Tag-Based Search (Datahike)
;; =============================================================================

(defn- query-by-single-tag
  "Query Datahike metadata store for entries matching a single tag.
   Returns seq of entry ID strings."
  ([tag]
   (query-by-single-tag tag nil))
  ([tag project-ids]
   (cond
     (nil? project-ids)
     (try-invoke 'hive-knowledge.vector.metadata-store/find-by-tags
                 [] [tag])

     (empty? project-ids)
     []

     :else
     (->> project-ids
          (mapcat #(try-invoke 'hive-knowledge.vector.metadata-store/find-by-tags
                               [] [tag] {:project-id %}))
          distinct
          vec))))

(defn- query-entries-by-tags
  "Query for entries matching ANY of the candidate tags (OR-union).
   Parallel: each tag query runs bounded via wp/bounded-pmap.
   Returns map of {entry-id #{matched-tags}} for scoring."
  ([tags]
   (query-entries-by-tags tags nil))
  ([tags project-ids]
   (when (seq tags)
     (let [;; Parallel tag queries — each returns [tag [ids...]]
           tag-results (wp/bounded-pmap {:concurrency 4 :timeout-ms 5000}
                                        (fn [tag]
                                          [tag (query-by-single-tag tag project-ids)])
                                        tags)]
       (reduce
        (fn [acc [tag ids]]
          (reduce (fn [a id] (update a id (fnil conj #{}) tag))
                  acc ids))
        {} tag-results)))))

;; =============================================================================
;; KG Neighbor Expansion
;; =============================================================================

(def ^:private structural-relations
  "KG relations carrying semantic meaning (not noise)."
  #{:implements :supersedes :depends-on :refines
    :contradicts :derived-from :applies-to})

(defn- kg-neighbors
  "Get structurally-connected neighbor IDs for a node.
   Filters to meaningful relations only."
  [node-id]
  (let [get-from (try-resolve 'hive-mcp.knowledge-graph.edges/get-edges-from)
        get-to   (try-resolve 'hive-mcp.knowledge-graph.edges/get-edges-to)]
    (when (and get-from get-to)
      (try
        (let [outgoing (->> (get-from node-id)
                            (filter #(structural-relations (:kg-edge/relation %)))
                            (map :kg-edge/to))
              incoming (->> (get-to node-id)
                            (filter #(structural-relations (:kg-edge/relation %)))
                            (map :kg-edge/from))]
          (vec (distinct (concat outgoing incoming))))
        (catch Exception e
          (log/debug "kg-neighbors failed for" node-id (ex-message e))
          [])))))

(defn- expand-via-kg
  "Expand a set of entry IDs via KG structural edges.
   Parallel: each seed node's neighbor lookup runs bounded via wp/bounded-pmap.
   Returns set of neighbor IDs not already in the input set."
  [entry-ids]
  (when (seq entry-ids)
    (let [seed-set (set entry-ids)
          seeds (vec (take 5 entry-ids))
          ;; Parallel neighbor lookups — independent I/O per node
          neighbor-batches (wp/bounded-pmap {:concurrency 4 :timeout-ms 5000}
                                            kg-neighbors seeds)
          neighbors (->> (mapcat identity neighbor-batches)
                         (remove seed-set)
                         (distinct)
                         (take 10)
                         set)]
      neighbors)))

;; =============================================================================
;; Result Fetching & Formatting
;; =============================================================================

(defn- fetch-entry-preview
  "Fetch a memory entry and format as a search result preview.
   Uses vectordb.facade/get-entry-by-id (provider-agnostic — routes to
   Chroma/Milvus/Qdrant per the :default slot). Returns a domain map
   with :id :type :tags (vec) :document etc."
  [entry-id]
  (when-let [get-fn (try-resolve 'hive-mcp.vectordb.facade/get-entry-by-id)]
    (try
      (let [entry (get-fn entry-id)]
        (when entry
          (let [text (or (:document entry) (:content entry))]
            {:id (:id entry)
             :type (:type entry)
             :tags (:tags entry)
             :project-id (:project-id entry)
             :distance nil  ;; no vector distance for tag/KG hits
             :preview (when (string? text)
                        (subs text 0 (min 200 (count text))))
             :source "enrichment"})))
      (catch Exception e
        (log/debug "fetch-entry-preview failed for" entry-id (ex-message e))
        nil))))

;; =============================================================================
;; Search Result Deduplication
;; =============================================================================

(defn- content-hash-prefix
  "First 16 chars of content as a cheap identity hash."
  [content]
  (when (and (string? content) (pos? (count content)))
    (subs content 0 (min 16 (count content)))))

(defn- title-words
  "Extract lowercase word set from first line of content."
  [text]
  (when (and (string? text) (seq text))
    (let [first-line (first (str/split-lines text))]
      (when first-line
        (set (str/split (str/lower-case first-line) #"\s+"))))))

(defn- title-jaccard
  "Jaccard similarity between word sets of two texts' first lines."
  [a b]
  (let [wa (title-words a)
        wb (title-words b)]
    (if (or (nil? wa) (nil? wb) (and (empty? wa) (empty? wb)))
      0.0
      (let [intersection (count (cset/intersection wa wb))
            union        (count (cset/union wa wb))]
        (if (zero? union) 0.0 (double (/ intersection union)))))))

(defn- edge-count-for
  "Get edge count for a result entry. Uses KG edges if available.
   Falls back to 0 instead of querying KG (avoids hang during dedup)."
  [result]
  (or (:edge-count result) 0))

(defn- result-text
  "Extract the best available text content from a search result.

   Order of preference:
   1. :preview      — explicit short preview (set by enrichment fetchers)
   2. :document     — full document text
   3. :content      — alternative document key
   4. :title        — one-line title (THIS IS THE PRODUCTION FALLBACK —
                      vanilla MCP results carry only :title; without it
                      every result hashed to nil and exact-dedup collapsed
                      everything into a single cluster)
   5. \"\"             — last-resort empty string (caller must guard)"
  [result]
  (or (:preview result)
      (:document result)
      (:content result)
      (:title result)
      ""))

(defn- pick-richest
  "From a group of duplicate results, keep the one with most KG edges."
  [group]
  (if (= 1 (count group))
    (first group)
    (->> group (sort-by edge-count-for >) first)))

(defn- exact-dedup
  "Phase 1 dedup: group by content-hash prefix, keep richest per group.

   Group key falls back to (:id result) when content-hash-prefix is nil
   (e.g. when result-text returns \"\" for a result missing all text fields).
   Without the :id fallback every text-less result hashed to a single nil
   key and the whole vanilla list collapsed into one cluster."
  [results]
  (->> results
       (group-by (fn [r]
                   (or (content-hash-prefix (result-text r))
                       (:id r)
                       (gensym "no-id-"))))
       vals
       (mapv pick-richest)))

(defn- near-duplicate-of-any?
  "True when result's title is > 0.85 Jaccard similar to any kept result."
  [kept result]
  (let [text (result-text result)]
    (some #(> (title-jaccard text (result-text %)) 0.85) kept)))

(defn- near-dedup
  "Phase 2: Collapse results with title Jaccard > 0.85."
  [results]
  (reduce (fn [acc result]
            (if (near-duplicate-of-any? acc result)
              acc
              (conj acc result)))
          []
          results))

(defn deduplicate-by-concept
  "Cluster search results by content similarity. Return one per cluster.
   Phase 1: exact dedup via content-hash prefix (first 16 chars).
   Phase 2: near-dedup via title Jaccard > 0.85."
  [results]
  (if (<= (count results) 1)
    (vec results)
    (vec (near-dedup (exact-dedup results)))))

;; =============================================================================
;; Merge & Re-rank
;; =============================================================================

(defn- candidate-allowed?
  "True when an enrichment candidate obeys caller type/project constraints.
   Nil :project-ids means explicit unscoped search; an empty set allows none."
  [{:keys [type project-ids]} entry]
  (and (or (nil? type)
           (= (name type) (some-> (:type entry) name)))
       (or (nil? project-ids)
           (contains? project-ids (:project-id entry)))))

(defn- compound-tag-hit?
  "Hyphenated matched tags encode a multi-token concept and outrank a weak
   vector-only hit. Single generic words remain lower-priority enrichment."
  [entry]
  (boolean (some #(str/includes? % "-") (:matched-tags entry))))

(defn- usage-attrs-for
  "Fetch the usage attributes (:helpful-count :unhelpful-count :access-count
   :type :created) for the merged candidate IDS, by id, from the store.

   Called ONLY when the usage rerank is enabled — the off path reads nothing.
   `fetch-fn` is the injectable seam (tests pass a map lookup keyed by id
   vector); by default the entries are batch-read through the host facade.
   A failed read answers {}, which makes every factor neutral: no usage
   evidence can never demote a hit."
  ([ids] (usage-attrs-for ids nil))
  ([ids fetch-fn]
   (let [ids (vec (distinct (remove nil? ids)))]
     (if (empty? ids)
       {}
       (try
         (let [entries (if fetch-fn
                         (fetch-fn ids)
                         (let [get-entries (try-resolve
                                            'hive-mcp.vectordb.facade/get-entries-by-ids)]
                           (if get-entries (get-entries ids) [])))]
           (usage-rerank/attrs-by-id entries))
         (catch Exception e
           (log/debug "smart-search usage attrs fetch failed:" (ex-message e))
           {}))))))

(defn- apply-usage-rerank
  "Apply the opt-in usage / recency / usefulness factor to the merged
   candidate list (see hive-knowledge.memory.usage-rerank).

   `opts` is the policy map `usage-rerank/rerank-opts` builds —
   {:enabled? :config :now-ms} — plus the optional test seams :attrs-by-id
   (a pre-built {id attrs}) and :fetch-fn.

   With the flag off (the default, and the nil case) this returns the SAME
   candidates in the SAME order and reads nothing from the store, so the
   default search answers exactly as they did before the factor existed."
  [merged opts]
  (let [merged (vec merged)]
    (if-not (:enabled? opts)
      merged
      ;; Total: any failure here answers the merged input unchanged. A throw
      ;; would reach enrich-search's outer catch and discard the WHOLE
      ;; enrichment (tag hits, KG expansion, suppression), not just the factor.
      (try
        (let [attrs (or (:attrs-by-id opts)
                        (usage-attrs-for (map :id merged) (:fetch-fn opts)))]
          (usage-rerank/rerank-if-enabled merged attrs
                                          {:enabled? true
                                           :config   (:config opts)
                                           :now-ms   (:now-ms opts)}))
        (catch Exception e
          (log/warn "smart-search usage rerank failed, keeping merged order:"
                    (ex-message e))
          merged)))))

(defn- merge-results
  "Merge vanilla vector results with tag-based and KG-expansion results.
   Deduplicates by ID. Enrichment hits that overlap with vanilla get a boost.

   Scoring:
   - Vanilla results keep their vector distance ranking
   - Tag hits: boosted proportional to number of matching tags
   - KG hits: included at end (structural relevance)
   - Entries appearing in multiple sources get priority

   `rerank-opts` is the opt-in usage/recency/usefulness policy
   (hive-knowledge.memory.usage-rerank). Absent or :enabled? false leaves the
   merged order untouched; enabled multiplies each candidate's rank-relevance
   by its usage factor before dedup, so the factor can reorder but never add
   or drop a candidate."
  ([vanilla-results tag-hits-map kg-ids max-results]
   (merge-results vanilla-results tag-hits-map kg-ids max-results nil nil))
  ([vanilla-results tag-hits-map kg-ids max-results constraints]
   (merge-results vanilla-results tag-hits-map kg-ids max-results constraints nil))
  ([vanilla-results tag-hits-map kg-ids max-results constraints rerank-opts]
   (let [vanilla-ids (set (map :id vanilla-results))
        ;; Tag results not already in vanilla
        tag-only-ids (remove vanilla-ids (keys tag-hits-map))
        tag-results (->> (wp/bounded-pmap {:concurrency 4 :timeout-ms 10000}
                                          fetch-entry-preview tag-only-ids)
                         (remove nil?)
                         (filter #(candidate-allowed? constraints %))
                         (mapv #(assoc % :matched-tags
                                       (vec (get tag-hits-map (:id %) #{})))))
        ;; KG results not in vanilla or tag sets
        all-seen (cset/union vanilla-ids (set tag-only-ids))
        kg-only-ids (remove all-seen kg-ids)
        kg-results (->> (wp/bounded-pmap {:concurrency 4 :timeout-ms 10000}
                                         fetch-entry-preview kg-only-ids)
                        (remove nil?)
                        (filter #(candidate-allowed? constraints %))
                        vec)
        ;; Boost vanilla results that also have tag matches
        boosted-vanilla (mapv (fn [r]
                                (if-let [matched-tags (get tag-hits-map (:id r))]
                                  (assoc r :tag-boost (count matched-tags)
                                         :matched-tags (vec matched-tags))
                                  r))
                              vanilla-results)
        ;; Compound tag-only hits are exact multi-token concept matches. Let
        ;; them displace weak vector-only tail rows while keeping generic
        ;; single-word tags and KG expansion below vanilla results.
        sorted-vanilla (sort-by #(- (or (:tag-boost %) 0)) boosted-vanilla)
        sorted-tags (sort-by #(- (count (:matched-tags %))) tag-results)
        compound-tags (filter compound-tag-hit? sorted-tags)
        generic-tags (remove compound-tag-hit? sorted-tags)
        ;; The relevance-only ordering every candidate is ranked within. The
        ;; opt-in usage factor reads positions in THIS list, so with the flag
        ;; off (the default) `apply-usage-rerank` hands it straight back.
        merged (vec (concat compound-tags sorted-vanilla generic-tags kg-results))]
     (vec (take max-results
                (deduplicate-by-concept
                 (apply-usage-rerank merged rerank-opts)))))))

;; =============================================================================
;; Core Enrichment Logic
;; =============================================================================

(defn- stage-extract-tags
  "Stage 1: pure tag extraction from query. Always returns ok."
  [{:keys [query] :as state}]
  (r/ok (assoc state :candidate-tags (search-tags/extract-search-tags query))))

(defn- stage-fan-out
  "Stage 2: launch tag query + KG-from-vanilla concurrently. Returns ok
   with futures attached. Failures inside futures get clamped to {}/#{}
   when deref'd in stage-collect, so this stage cannot return err."
  [{:keys [vanilla-results candidate-tags constraints] :as state}]
  (let [vanilla-ids (mapv :id vanilla-results)
        tag-future       (future (if (seq candidate-tags)
                                   (query-entries-by-tags candidate-tags
                                                          (:project-ids constraints))
                                   {}))
        kg-vanilla-future (future (if (seq vanilla-ids)
                                    (expand-via-kg (take 5 vanilla-ids))
                                    #{}))]
    (r/ok (assoc state
                 :tag-future tag-future
                 :kg-vanilla-future kg-vanilla-future))))

(defn- stage-collect
  "Stage 3: deref tag + KG futures with timeouts and run the second KG
   pass seeded from top tag hits. Pure clamping — no err path."
  [{:keys [tag-future kg-vanilla-future] :as state}]
  (let [tag-hits-map    (deref tag-future       10000 {})
        kg-from-vanilla (deref kg-vanilla-future 10000 #{})
        top-tag-ids     (take 3 (sort-by #(- (count (val %))) tag-hits-map))
        kg-from-tags    (deref (future (if (seq top-tag-ids)
                                         (expand-via-kg (map key top-tag-ids))
                                         #{}))
                               10000 #{})
        kg-ids          (cset/union (or kg-from-vanilla #{})
                                    (or kg-from-tags    #{}))]
    (log/debug "smart-search collect:"
               {:tag-hits (count tag-hits-map) :kg-ids (count kg-ids)})
    (r/ok (assoc state
                 :tag-hits-map tag-hits-map
                 :kg-ids kg-ids))))

(defn- logic-search-enabled?
  "Resolve the logic-search feature flag.

   Resolution priority (highest → lowest):
     1. Per-call `override?` (passed through state from MCP tool args)
     2. hive-mcp config-file `services.smart-search.logic-search-enabled?`
     3. Env var HIVE_LOGIC_SEARCH (boolean coercion)
     4. defconfig :default — true (post-W3, an earlier design decision)

   Delegates to `hive-knowledge.memory.config/logic-search-enabled?`
   for the env+file resolution; this thin wrapper is the var test code
   targets via with-redefs.

   `override?` is a boolean (when present) or nil (defer to config)."
  ([]          (logic-search-enabled? nil))
  ([override?] (memcfg/logic-search-enabled? override?)))

(def ^:dynamic *enrichment-warnings*
  "Atom (vector of message-strings) bound by the smart-search interceptor
   for the duration of one enrichment pass. Stages append diagnostics
   here when they degrade gracefully — interceptor reads after and
   splices into the MCP response under :warnings so the user sees a
   recovery hint without losing vanilla results."
  nil)

(defn- record-warning!
  "Append `msg` to `*enrichment-warnings*` when bound. No-op outside
   the interceptor (e.g. direct enrich-search calls in tests)."
  [msg]
  (when-let [a *enrichment-warnings*]
    (swap! a conj msg)))

(defn- logic-failure-message
  "Build a hive-help-shaped warning explaining the logic-stage degradation
   and how the user can disable it for the next call. Cause is either an
   `r/err` payload (`:error` key) or a Throwable."
  [cause]
  (let [reason (cond
                 (instance? Throwable cause) (str (class cause) ": " (.getMessage cause))
                 (map? cause)                (or (:error cause) (pr-str cause))
                 :else                       (pr-str cause))]
    (help/join-lines
     "logic-search enrichment stage failed; vanilla + tag/KG results returned."
     ""
     (str "REASON: " reason)
     ""
     "HINT: retry with HIVE_LOGIC_SEARCH=false to skip the logic stage entirely,"
     "      or HIVE_LOGIC_SEARCH=true (default) to keep it on."
     ""
     "WRONG: HIVE_LOGIC_SEARCH=False"
     "RIGHT: HIVE_LOGIC_SEARCH=false")))

(defn- stage-logic-rerank
  "Stage 3.5 — logic-search enrichment. ISP+DIP-aligned:
   depends on `hive-knowledge.memory.kgmem/IKGMem`, never on a concrete
   store. Skipped when:
     - HIVE_LOGIC_SEARCH explicitly disabled (false/0/off/no)
     - No IKGMem default registered (kgmem/get-default returns nil)
     - Vanilla seed list is empty

   On failure (logic search throws or returns err) the stage passes
   `state` through unchanged AND records a hive-help-shaped warning
   into `*enrichment-warnings*` (when bound) so the interceptor can
   surface it to the user under :warnings. Graceful degradation —
   failures must NEVER demote the result set the user already has
   from the vanilla path.

   Successful runs splice logic-discovered ids into `:tag-hits-map`
   (each id mapped to a sentinel #{\"logic\"} tag) so the existing
   `merge-results` promotes them alongside tag/KG hits — no rewrite
   of merge required."
  [{:keys [vanilla-results tag-hits-map query logic-search-override
           include-superseded?]
    :as state}]
  (if (or (not (logic-search-enabled? logic-search-override))
          (nil? (kgmem/get-default))
          (empty? vanilla-results))
    (r/ok state)
    (let [seed-ids (mapv :id vanilla-results)
          spec     (cond-> (ls/spec-from-query query)
                     include-superseded? (assoc :include-superseded? true))
          outcome  (try (ls/search spec {:seed-ids seed-ids :depth 1 :limit 50})
                        (catch Throwable t t))]
      (cond
        (instance? Throwable outcome)
        (do (log/debug "smart-search logic-stage threw, pass-through:"
                       (.getMessage ^Throwable outcome))
            (record-warning! (logic-failure-message outcome))
            (r/ok state))

        (r/ok? outcome)
        (let [logic-ids (set (:ok outcome))
              new-ids   (clojure.set/difference logic-ids (set seed-ids))
              spliced   (reduce (fn [m id]
                                  (update m id (fnil into #{}) #{"logic"}))
                                tag-hits-map
                                new-ids)]
          (log/debug "smart-search logic-stage:"
                     {:seeds (count seed-ids)
                      :logic-hits (count logic-ids)
                      :new (count new-ids)})
          (r/ok (assoc state :tag-hits-map spliced)))

        :else
        (do (log/debug "smart-search logic-stage err, pass-through:"
                       (:error outcome))
            (record-warning! (logic-failure-message outcome))
            (r/ok state))))))

(defn- stage-suppress
  "Stage 3.9 — the CORRECTNESS boundary. Drops every id a newer entry
   `:supersedes` from ALL THREE inflows to the merge:

     :vanilla-results  — the direct vector hits. THIS is the one that leaked:
                         a superseded entry is semantically adjacent to its own
                         correction, so it lands as a vanilla hit, becomes a
                         logic-search SEED, and `stage-logic-rerank` is
                         additive-only (it splices NEW ids in and never
                         subtracts) — so `not-suppressed*` inside the logic
                         goal could never delete it.
     :tag-hits-map     — tag OR-union hits, never suppression-aware.
     :kg-ids           — `expand-via-kg` walks :supersedes/:contradicts by
                         design (that is how a correction is FOUND from the
                         entry it corrects); we keep the edge and drop the loser.

   MUST NOT consult `logic-search-enabled?`. Correctness is not a rerank
   preference, and a search that returns a retracted memory is wrong whatever
   the toggle says. Guarded only on the audit opt-in.

   With no IKGMem registered, `suppression/suppressed-ids` falls back to the
   hive-mcp KG edge reader directly; with neither available there is no KG, so
   there are no edges and nothing to suppress — vacuously safe."
  [{:keys [vanilla-results tag-hits-map kg-ids include-superseded?] :as state}]
  (if include-superseded?
    (r/ok state)
    (let [ids (concat (map :id vanilla-results) (keys tag-hits-map) kg-ids)
          bad (sup/suppressed-ids (kgmem/get-default) ids nil)]
      (if (empty? bad)
        (r/ok state)
        (do
          (log/debug "smart-search suppress:" {:suppressed (count bad)})
          (r/ok (assoc state
                       :vanilla-results (into [] (remove #(bad (:id %))) vanilla-results)
                       :tag-hits-map    (apply dissoc tag-hits-map bad)
                       :kg-ids          (into #{} (remove bad) kg-ids))))))))

(defn- stage-merge-rerank
  "Stage 4: merge vanilla + tag-only + kg-only into a single ranked vec,
   dedup by content-hash with :id fallback. Returns ok with :enriched.

   `:rerank-opts` (when enabled) is the opt-in usage/recency/usefulness
   policy; absent it the merge keeps its relevance-only order."
  [{:keys [vanilla-results tag-hits-map kg-ids max-results constraints
           rerank-opts] :as state}]
  (r/ok (assoc state
               :enriched
               (merge-results vanilla-results tag-hits-map kg-ids max-results
                              constraints rerank-opts))))

(defn- enrich-pipeline
  "Railway pipeline for smart-search enrichment. Each stage returns a
   Result; first err short-circuits the chain. Falls back to the input
   vanilla list if the chain ever errs (graceful degradation).

   Stages (in order):
     stage-extract-tags  — pure tag extraction from query
     stage-fan-out       — launch tag + KG futures in parallel
     stage-collect       — deref futures, run second-pass KG expansion
     stage-logic-rerank  — IKGMem-backed core.logic enrichment
                           (default ON post-W3; per-call override
                            wins, then config.edn, then HIVE_LOGIC_SEARCH)
     stage-suppress      — negative-edge suppression. NOT toggleable.
                           Runs after logic-rerank (which only ADDS) and
                           before the merge, so every inflow is scrubbed
                           exactly once.
     stage-merge-rerank  — final merge + dedup + truncate to max-results

   `logic-search-override` is the optional per-call boolean (e.g. from
   the MCP tool args). Pass nil to defer to config.
   `include-superseded?` is the per-call audit opt-in that disables
   stage-suppress (and the logic goal's own supersession filter)."
  [query vanilla-results max-results logic-search-override include-superseded? constraints]
  (r/let-ok [s0 (r/ok {:query query
                       :vanilla-results vanilla-results
                       :max-results max-results
                       :constraints constraints
                       :logic-search-override logic-search-override
                       :include-superseded? include-superseded?
                       ;; Opt-in usage/recency/usefulness factor. OFF unless
                       ;; the host config (or HIVE_RERANK_USAGE) enables it;
                       ;; false is the default and changes nothing.
                       :rerank-opts (usage-rerank/rerank-opts)})
             s1 (stage-extract-tags s0)
             s2 (stage-fan-out s1)
             s3 (stage-collect s2)
             s4 (stage-logic-rerank s3)
             s5 (stage-suppress s4)
             s6 (stage-merge-rerank s5)]
    (r/ok (:enriched s6))))

(defn enrich-search
  "Enrich vanilla memory search results with tag + KG awareness.

   Pipeline (railway):
     extract-tags → fan-out → collect → merge-rerank
   Each stage returns hive-dsl.result; the chain short-circuits on err
   and the outer rescue lowers err → vanilla (graceful degradation).

   Arguments:
     query           - Original search query string
     vanilla-results - Vector of vanilla search result maps
     max-results     - Maximum total results to return
     logic-search-override - Optional boolean: per-call flag override.
                             nil → defer to config (env + config.edn).
     include-superseded?   - Optional boolean: audit opt-in. true → keep
                             entries a newer entry supersedes. Default
                             (nil/false) → they are suppressed, always.

   Returns:
     Enriched results vector. Never throws — on any internal failure
     returns vanilla-results unchanged."
  ([query vanilla-results max-results]
   (enrich-search query vanilla-results max-results nil nil nil))
  ([query vanilla-results max-results logic-search-override]
   (enrich-search query vanilla-results max-results logic-search-override nil nil))
  ([query vanilla-results max-results logic-search-override include-superseded?]
   (enrich-search query vanilla-results max-results logic-search-override
                  include-superseded? nil))
  ([query vanilla-results max-results logic-search-override include-superseded?
    constraints]
   (try
    (let [outcome (enrich-pipeline query vanilla-results max-results
                                   logic-search-override include-superseded?
                                   constraints)]
      (if (r/ok? outcome)
        (let [enriched (:ok outcome)]
          (log/info "smart-search enrichment:"
                    {:query query
                     :vanilla (count vanilla-results)
                     :final (count enriched)})
          enriched)
        (do (log/warn "smart-search pipeline err, vanilla pass-through:"
                      (:error outcome))
            vanilla-results)))
    (catch Exception e
      (log/warn "smart-search enrichment threw, vanilla pass-through:"
                (ex-message e))
      vanilla-results))))

;; =============================================================================
;; Event Interceptor
;; =============================================================================

(defn- param-flag
  "Read a boolean MCP tool arg under any of `ks`. Presence-aware, so an
   explicit `false` is honored rather than collapsed by `or`. nil when absent."
  [params ks]
  (when (some? params)
    (some-> (some #(find params %) ks) val)))

(defn- param-value
  "Read first present MCP arg under keyword/string-compatible keys."
  [params ks]
  (when (some? params)
    (some-> (some #(find params %) ks) val)))

(defn- requested-limit
  "Caller result cap. Core validates it before interceptor execution."
  [params]
  (let [raw (param-value params [:limit "limit"])]
    (cond
      (integer? raw) (max 0 raw)
      (string? raw)  (try (max 0 (parse-long raw)) (catch Exception _ 10))
      :else          10)))

(defn- enrichment-constraints
  "Mirror core search type/project constraints for tag and KG enrichment.
   project-ids=nil only for explicit scope=all; otherwise candidates must be
   inside the effective project's visible hierarchy."
  [data params]
  (let [raw-scope (param-value params [:scope "scope"])
        scope-name (some-> raw-scope name)
        project-id (:scope data)
        include-descendants? (let [v (param-flag params [:include_descendants
                                                         :include-descendants
                                                         "include_descendants"])]
                               (if (some? v) (boolean v) true))
        visible (when (and project-id (not= scope-name "all"))
                  (if (= project-id "global")
                    ["global"]
                    (concat
                     (try-invoke 'hive-mcp.knowledge-graph.scope/visible-scopes
                                 [] project-id)
                     (when include-descendants?
                       (try-invoke 'hive-mcp.knowledge-graph.scope/descendant-scopes
                                   [] project-id)))))]
    {:type (param-value params [:type "type"])
     :project-ids (when-not (= scope-name "all") (set visible))}))

(defn- build-timed-interceptor
  "Build the smart-search interceptor using ->timed-interceptor if available,
   falling back to a plain map with internal try/catch if not.
   Runtime resolution avoids compile-time coupling to hive-events version."
  []
  (let [timed-ctor (try-resolve 'hive.events.interceptor/->timed-interceptor)
        after-fn (fn [context]
                   (try
                     (let [effects (:effects context)
                           mcp-resp (:mcp-response effects)]
                       (if (or (nil? mcp-resp) (:isError mcp-resp))
                         context
                         (let [json-text (:text mcp-resp)
                               data (rescue nil
                                      ((requiring-resolve 'clojure.data.json/read-str)
                                                                             json-text :key-fn keyword))]
                           (if (and data (:results data) (:query data))
                             (let [query (:query data)
                                   raw-vanilla (:results data)
                                   ;; Per-call override via MCP tool args:
                                   ;; event = [:memory/search params]; params
                                   ;; can carry :logic_search (boolean) — wins
                                   ;; over env + config.edn. The schema is
                                   ;; contributed by hive-knowledge IAddon
                                   ;; (init/schema-extensions "memory") so
                                   ;; hive-mcp core never imports the param.
                                   ;; Keyed `:logic_search` to match MCP JSON
                                   ;; convention (cf. :include_kg).
                                   event (get-in context [:coeffects :event])
                                   params (when (vector? event) (second event))
                                   ;; Relevance floor BEFORE enrichment: weak
                                   ;; vector hits must not seed tag/KG expansion
                                   ;; nor fill the caller's limit. The limit is
                                   ;; still the caller's; fewer rows is fine.
                                   {vanilla :kept
                                    fl-dropped :dropped
                                    fl :floor} (floor/floor-vanilla params raw-vanilla)
                                   max-results (requested-limit params)
                                   constraints (enrichment-constraints data params)
                                   override? (param-flag params [:logic_search
                                                                 :logic-search])
                                   ;; Audit opt-in: `include_superseded` keeps
                                   ;; entries a newer entry supersedes. Absent
                                   ;; ⇒ they are suppressed — the default is
                                   ;; correctness, not history.
                                   incl-sup? (param-flag params [:include_superseded
                                                                 :include-superseded])
                                   warnings (atom [])
                                   enriched (binding [*enrichment-warnings* warnings]
                                              (->> (enrich-search query vanilla max-results
                                                                  override? incl-sup?
                                                                  constraints)
                                                   (take max-results)
                                                   vec))
                                   ws @warnings
                                   new-data (cond-> (assoc data
                                                           :results enriched
                                                           :count (count enriched)
                                                           :enriched? true
                                                           :vanilla-count (count raw-vanilla))
                                              fl (assoc :relevance-floor fl
                                                        :floor-dropped (count fl-dropped))
                                              (seq ws) (assoc :warnings ws))
                                   new-json ((requiring-resolve 'clojure.data.json/write-str)
                                             new-data)
                                   new-resp (assoc mcp-resp :text new-json)]
                               (assoc-in context [:effects :mcp-response] new-resp))
                             context))))
                     (catch Exception e
                       (log/warn "smart-search interceptor failed, passing through:"
                                 (ex-message e))
                       context)))]
    (if timed-ctor
      (timed-ctor :id :hk/smart-search-enrichment
                  :timeout-ms 15000
                  :after after-fn)
      ;; Fallback: plain interceptor (no timeout safety net)
      {:id :hk/smart-search-enrichment :after after-fn})))

(def smart-search-interceptor
  "After-phase interceptor that enriches :memory/search results.
   Uses ->timed-interceptor (15s budget) when available — if enrichment
   exceeds the budget, context passes through unchanged (graceful degradation).

   Appended to the :memory/search event handler chain via register!."
  (build-timed-interceptor))

;; =============================================================================
;; Registration
;; =============================================================================

(defn register!
  "Append the smart-search interceptor to the :memory/search event chain.
   Idempotent, skips if already registered.
   Called from hive-knowledge.init during addon initialization."
  []
  (let [appended? (ev/append-interceptor! :memory/search smart-search-interceptor)]
    (if appended?
      (log/info "smart-search: interceptor registered on :memory/search")
      (log/debug "smart-search: interceptor already registered, skipping"))
    appended?))
