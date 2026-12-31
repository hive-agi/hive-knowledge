;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.memory.smart-search
  "Smart memory search enrichment — `:after` interceptor for `:memory/search`.

   Enriches vanilla vector search results with:
   1. Concept/tag extraction from query text
   2. Tag-based Datahike queries (AND-intersection, zero embedding cost)
   3. KG neighbor traversal from top hits (structural edges only)
   4. Merge: the store's rows keep their order (memory.search-ranking)

   Follows the Super-Powering Basic Tools axiom:
   'Agents don't need new tools — they need existing tools enriched
    with structural context.'

   Hook: a step on the :memory/search event, off unless the operator sets
   services.smart-search.enabled? (memory.config). The answer says under
   :enrichment whether the step ran, was late or failed (memory.search-answer).
   OCP: hive-mcp unchanged — enrichment injected from hive-knowledge addon.

   SOLID-S: Single Responsibility — search enrichment only.
   SOLID-O: Open for extension via additional enrichment strategies."
  (:require [clojure.set :as cset]
            [hive-weave.parallel :as wp]
            [taoensso.timbre :as log]
            [hive-dsl.result :as r]
            [hive-help.core :as help]
            [hive-knowledge.memory.kgmem :as kgmem]
            [hive-knowledge.memory.logic-search :as ls]
            [hive-knowledge.memory.config :as memcfg]
            [hive-knowledge.memory.relevance-floor :as floor]
            [hive-knowledge.memory.suppression :as sup]
            [hive-knowledge.memory.search-tags :as search-tags]
            [hive-knowledge.memory.usage-rerank :as usage-rerank]
            [hive-dsl.resolve :refer [try-resolve]]
            [clojure.data.json :as json]
            [hive-weave.safe :as safe]
            [hive-knowledge.memory.event-step :as event-step]
            [hive-knowledge.memory.search-answer :as search-answer]
            [hive-knowledge.memory.search-ranking :as ranking]))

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
  "Entry ids the Datahike metadata store has for TAG, in PROJECT-IDS (nil = all
   projects). Empty when that store is not on the classpath; throws when it
   fails."
  [tag project-ids]
  (if-let [find-by-tags (try-resolve 'hive-knowledge.vector.metadata-store/find-by-tags)]
    (if (nil? project-ids)
      (find-by-tags [tag])
      (into [] (comp (mapcat #(find-by-tags [tag] {:project-id %})) (distinct)) project-ids))
    []))

(defn- query-entries-by-tags
  "Entries matching ANY of TAGS, as {entry-id #{matched-tag}}. FIND-IDS answers
   the ids of one tag in the visible projects. Throws when a tag could not be
   looked up, so that a failed search does not read as one without hits."
  ([tags]
   (query-entries-by-tags tags nil))
  ([tags project-ids]
   (query-entries-by-tags tags project-ids query-by-single-tag))
  ([tags project-ids find-ids]
   (reduce (fn [acc [tag ids]]
             (reduce #(update %1 %2 (fnil conj #{}) tag) acc ids))
           {}
           (wp/bounded-pmap-strict {:concurrency 4 :timeout-ms 5000}
                                   (fn [tag] [tag (find-ids tag project-ids)])
                                   tags))))

;; =============================================================================
;; KG Neighbor Expansion
;; =============================================================================

(def ^:private structural-relations
  "KG relations carrying semantic meaning (not noise)."
  #{:implements :supersedes :depends-on :refines
    :contradicts :derived-from :applies-to})

(defn- kg-neighbors
  "Ids linked to NODE-ID by a meaningful relation, either way. Empty without a
   graph on the classpath; throws when the graph fails."
  [node-id]
  (let [get-from (try-resolve 'hive-mcp.knowledge-graph.edges/get-edges-from)
        get-to   (try-resolve 'hive-mcp.knowledge-graph.edges/get-edges-to)
        linked   (fn [edges end]
                   (keep #(when (structural-relations (:kg-edge/relation %)) (end %)) edges))]
    (if (and get-from get-to)
      (vec (distinct (concat (linked (get-from node-id) :kg-edge/to)
                             (linked (get-to node-id) :kg-edge/from))))
      [])))

(defn- expand-via-kg
  "At most ten ids the graph links to the first five of ENTRY-IDS and that are
   not among them. NEIGHBORS answers the links of one id. Throws when one could
   not be read."
  ([entry-ids] (expand-via-kg entry-ids kg-neighbors))
  ([entry-ids neighbors]
   (into #{}
         (comp cat (remove (set entry-ids)) (distinct) (take 10))
         (wp/bounded-pmap-strict {:concurrency 4 :timeout-ms 5000}
                                 neighbors
                                 (vec (take 5 entry-ids))))))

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
      ;; would fail the WHOLE enrichment, not just the factor.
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

(defn- previews
  "The rows of IDS the caller may see, in the order of IDS."
  [constraints ids]
  (->> (wp/bounded-pmap {:concurrency 4 :timeout-ms 10000} fetch-entry-preview ids)
       (remove nil?)
       (filterv #(candidate-allowed? constraints %))))

(defn- merge-results
  "The answer: the store's rows, then the rows the enrichment adds, in the
   order of `search-ranking/arrange`, at most MAX-RESULTS.

   TAG-HITS-MAP is {id #{matched-tag}}, KG-IDS the ids the graph added. A store
   row that also matched tags names them in :matched-tags and keeps its place.
   RERANK-OPTS is the opt-in usage policy (`usage-rerank`); absent or switched
   off it changes nothing."
  ([vanilla-results tag-hits-map kg-ids max-results]
   (merge-results vanilla-results tag-hits-map kg-ids max-results nil nil))
  ([vanilla-results tag-hits-map kg-ids max-results constraints]
   (merge-results vanilla-results tag-hits-map kg-ids max-results constraints nil))
  ([vanilla-results tag-hits-map kg-ids max-results constraints rerank-opts]
   (let [with-tags  (fn [row]
                      (if-let [tags (get tag-hits-map (:id row))]
                        (assoc row :matched-tags (vec (sort tags)))
                        row))
         store-ids  (set (map :id vanilla-results))
         tag-ids    (into [] (comp (map first) (remove store-ids))
                          (ranking/rank-tag-hits tag-hits-map))
         linked-ids (into [] (remove (into store-ids tag-ids))
                          (ranking/newest-first kg-ids))]
     (ranking/arrange {:store  (mapv with-tags vanilla-results)
                       :tagged (mapv with-tags (previews constraints tag-ids))
                       :linked (previews constraints linked-ids)
                       :limit  max-results}
                      #(apply-usage-rerank % rerank-opts)))))

;; =============================================================================
;; Core Enrichment Logic
;; =============================================================================

(defn- stage-extract-tags
  "Stage 1: pure tag extraction from query. Always returns ok."
  [{:keys [query] :as state}]
  (r/ok (assoc state :candidate-tags (search-tags/extract-search-tags query))))

(def ^:private live-lookups
  "Where the added rows come from.
     :tag-hits  fn of tags and the visible project ids -> {id #{matched-tag}}
     :linked    fn of ids -> set of the ids the graph links to them"
  {:tag-hits query-entries-by-tags
   :linked   expand-via-kg})

(defn- stage-fan-out
  "Stage 2: start the tag lookup and the graph lookup of the best rows. Returns
   ok with the futures attached and the one deadline all lookups share;
   stage-collect reads them."
  [{:keys [vanilla-results candidate-tags constraints lookups lookup-ms] :as state}]
  (let [{:keys [tag-hits linked]} lookups
        best (into [] (comp (map :id) (take 5)) vanilla-results)]
    (r/ok (assoc state
                 :deadline          (+ (System/nanoTime) (* 1000000 lookup-ms))
                 :tag-future        (future (if (seq candidate-tags)
                                              (tag-hits candidate-tags (:project-ids constraints))
                                              {}))
                 :kg-vanilla-future (future (if (seq best) (linked best) #{}))))))

(defn- in-time
  "[value late] of the future REF: its value and nil, or FALLBACK and [SOURCE]
   when it failed or did not answer by DEADLINE (System/nanoTime). A late one
   is cancelled."
  [deadline ref fallback source]
  (let [left-ms (max 0 (quot (- deadline (System/nanoTime)) 1000000))
        v (try (deref ref left-ms ::late)
               (catch java.util.concurrent.ExecutionException e
                 (log/warn "smart-search:" source "failed:" (ex-message (ex-cause e)))
                 ::late))]
    (if (= ::late v)
      (do (future-cancel ref)
          [fallback [source]])
      [(or v fallback) nil])))

(defn- stage-collect
  "Stage 3: collect the tag and graph lookups and run the second graph pass
   from the best tag hits, all by the deadline of stage-fan-out. A lookup that
   is late counts as empty and is named under :late."
  [{:keys [tag-future kg-vanilla-future lookups deadline] :as state}]
  (let [[tag-hits-map tags-late] (in-time deadline tag-future {} "tag search")
        [from-rows rows-late]    (in-time deadline kg-vanilla-future #{} "graph links of the results")
        seeds                    (mapv first (take 3 (ranking/rank-tag-hits tag-hits-map)))
        [from-tags seeds-late]   (if (seq seeds)
                                   (in-time deadline (future ((:linked lookups) seeds)) #{}
                                            "graph links of the tag hits")
                                   [#{} nil])]
    (r/ok (assoc state
                 :tag-hits-map tag-hits-map
                 :kg-ids (cset/union from-rows from-tags)
                 :late (into [] cat [tags-late rows-late seeds-late])))))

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

   On failure (logic search throws or returns err) the stage passes the
   results through and adds a hive-help-shaped message to :warnings, which the
   answer shows. A failure never demotes the rows the store answered.

   Successful runs splice logic-discovered ids into `:tag-hits-map`
   (each id mapped to a sentinel #{\"logic\"} tag) so `merge-results` adds
   them beside the tag hits."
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
      (if (and (not (instance? Throwable outcome)) (r/ok? outcome))
        (r/ok (assoc state :tag-hits-map
                     (reduce (fn [m id] (update m id (fnil into #{}) #{"logic"}))
                             tag-hits-map
                             (remove (set seed-ids) (:ok outcome)))))
        (r/ok (update state :warnings (fnil conj []) (logic-failure-message outcome)))))))

(defn- stage-suppress
  "Stage 3.9 — the CORRECTNESS boundary. Drops every id a newer entry
   `:supersedes` from all three inflows to the merge: the store's rows, the tag
   hits and the graph neighbours. `expand-via-kg` walks :supersedes by design,
   because that is how a correction is found from the entry it corrects; the
   edge stays and the loser goes.

   With :superseded-checked? the search handler has already left superseded
   entries out of the store's rows, by a rule that also knows whether the newer
   entry is still live and visible. Those rows are not checked a second time;
   the added ones are.

   MUST NOT consult `logic-search-enabled?`. Correctness is not a rerank
   preference. Guarded only on the audit opt-in.

   With no IKGMem registered, `suppression/suppressed-ids` falls back to the
   hive-mcp KG edge reader directly; with neither available there is no KG, so
   there are no edges and nothing to suppress — vacuously safe."
  [{:keys [vanilla-results tag-hits-map kg-ids include-superseded? superseded-checked?]
    :as state}]
  (if include-superseded?
    (r/ok state)
    (let [store-ids (map :id vanilla-results)
          added     (remove (set store-ids) (concat (keys tag-hits-map) kg-ids))
          bad       (sup/suppressed-ids (kgmem/get-default)
                                        (if superseded-checked? added (concat store-ids added))
                                        nil)]
      (r/ok (cond-> state
              (seq bad) (assoc :vanilla-results (into [] (remove #(bad (:id %))) vanilla-results)
                               :tag-hits-map    (reduce dissoc tag-hits-map bad)
                               :kg-ids          (into #{} (remove bad) kg-ids)))))))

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

(defn enrich
  "The Result of enriching the rows of one search: {:rows [row ..] :late
   [source ..] :warnings [message ..]}, or the first error of a stage.

     :query                what was searched for
     :rows                 the store's rows, best first
     :limit                most rows to answer
     :constraints          `candidate-allowed?` for rows the enrichment adds
     :logic-search         per-call switch of the logic stage, nil = config
     :include-superseded?  the audit opt-in: keep entries a newer one supersedes
     :superseded-checked?  the store's rows were already checked for that
     :lookup-ms            how long all tag and graph lookups together may take

   LOOKUPS are the ports of `live-lookups`.

   Stages: extract-tags, fan-out (tag and graph lookups), collect,
   logic-rerank, suppress (after every stage that adds), merge-rerank."
  ([request] (enrich live-lookups request))
  ([lookups {:keys [query rows limit constraints logic-search include-superseded?
                    superseded-checked? lookup-ms]
             :or   {lookup-ms 7500}}]
   (r/let-ok [s1 (stage-extract-tags {:query                 query
                                      :vanilla-results       (vec rows)
                                      :max-results           limit
                                      :constraints           constraints
                                      :lookups               lookups
                                      :lookup-ms             lookup-ms
                                      :logic-search-override logic-search
                                      :include-superseded?   include-superseded?
                                      :superseded-checked?   superseded-checked?
                                      :rerank-opts           (usage-rerank/rerank-opts)})
              s2 (stage-fan-out s1)
              s3 (stage-collect s2)
              s4 (stage-logic-rerank s3)
              s5 (stage-suppress s4)
              s6 (stage-merge-rerank s5)]
     (r/ok {:rows     (:enriched s6)
            :late     (vec (:late s6))
            :warnings (vec (:warnings s6))}))))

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

(defn- enrich-request
  "What `enrich` is asked for ANSWER, the parsed search answer, with ROWS left
   of it, and PARAMS, the caller's own."
  [answer rows params]
  {:query               (:query answer)
   :rows                rows
   :limit               (requested-limit params)
   :constraints         (enrichment-constraints answer params)
   :logic-search        (param-flag params [:logic_search :logic-search])
   :include-superseded? (param-flag params [:include_superseded :include-superseded])
   :superseded-checked? (search-answer/superseded-checked? answer)})

(defn- bounded
  "The Result of F, itself a Result, or an error when F throws or needs more
   than TIMEOUT-MS."
  [timeout-ms f]
  (let [outcome (safe/safe-future-call {:timeout-ms timeout-ms :name "smart-search"} f)]
    (if (r/ok? outcome) (:ok outcome) outcome)))

(defn- enriched-response
  "RESPONSE, whose parsed answer is ANSWER, enriched within TIMEOUT-MS. The
   lookups get half of it, so a slow one leaves time for the rest. When the
   enrichment is late or fails, the store's rows stay and the answer says why.
   The relevance floor comes first: weak hits must not seed the lookups."
  [response answer params {:keys [enrich timeout-ms]}]
  (let [found                        (:results answer)
        {:keys [kept dropped floor]} (floor/floor-vanilla params found)
        request                      (assoc (enrich-request answer kept params)
                                            :lookup-ms (quot timeout-ms 2))
        outcome                      (bounded timeout-ms #(enrich request))
        {:keys [rows warnings]}      (:ok outcome)]
    (assoc response :text
           (json/write-str
            (search-answer/render
             answer
             {:rows       (if (r/ok? outcome)
                            rows
                            (into [] (take (requested-limit params)) kept))
              :found      (count found)
              :enrichment (search-answer/enrichment outcome timeout-ms)
              :warnings   warnings
              :floor      floor
              :dropped    (count dropped)})))))

(defn step
  "The interceptor that enriches the answer of :memory/search.

     :enabled?    fn of no arguments, asked for every search
     :enrich      `enrich`, or a fake of it
     :timeout-ms  the longest the enrichment may take"
  [{:keys [enabled?] :as ports}]
  (event-step/switched
   enabled?
   {:id    :hk/smart-search-enrichment
    :after (fn [ctx]
             (let [response (get-in ctx [:effects :mcp-response])]
               (if-let [answer (search-answer/parse response)]
                 (assoc-in ctx [:effects :mcp-response]
                           (enriched-response response answer
                                              (second (get-in ctx [:coeffects :event]))
                                              ports))
                 ctx)))}))

;; =============================================================================
;; Registration
;; =============================================================================

(def ^:private time-limit-ms 15000)

(defn register!
  "Append the step to the :memory/search chain. True when the chain has it,
   false, with a warning, when the host never registered the event. ENABLED?
   defaults to the operator's switch, which is off unless set."
  ([] (register! memcfg/smart-search-enabled?))
  ([enabled?]
   (not= :missing
         (event-step/append! :memory/search
                             (step {:enabled?   enabled?
                                    :enrich     enrich
                                    :timeout-ms time-limit-ms})))))
