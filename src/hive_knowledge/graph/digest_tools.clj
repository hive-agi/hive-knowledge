;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.digest-tools
  "KG Supertool — overrides hive-mcp's core 'kg' tool via last-write-wins.

   Proxies all existing KG commands to hive-mcp's consolidated handler
   and adds new intelligence commands: digest, diff, suggest-branch,
   merge-candidates.

   This follows the addon supertool pattern: copy the tool schema,
   extend it, register under the same name. The IAddon tools method
   returns this definition, which overrides the core tool at registration
   time (addon tools are registered after core tools).

   Architecture:
   - New commands (digest, diff, etc.): handled locally in hive-knowledge
   - Existing commands (traverse, edge, etc.): proxied to hive-mcp via requiring-resolve
   - Help: merged command list from both sources"
  (:require [hive-knowledge.graph.digest :as digest]
            [hive-knowledge.graph.kg-vcs :as yg]
            [hive-knowledge.graph.navigate :as nav]
            [taoensso.timbre :as log]
            [hive-knowledge.graph-algos.mcp.topic :as ga-topic]
            [hive-knowledge.graph-algos.mcp.ranked-traverse :as ga-rt]
            [hive-knowledge.graph-algos.mcp.explain :as ga-explain]
            [hive-knowledge.graph-algos.mcp.connect :as ga-connect]
            [hive-knowledge.graph-algos.mcp.neighbors :as ga-neighbors]
            [hive-knowledge.graph-algos.mcp.synth-run :as ga-synth]
            [hive-knowledge.graph-algos.mcp.cluster :as ga-cluster]
            [hive-knowledge.graph-algos.mcp.gaps :as ga-gaps]
            [hive-knowledge.graph-algos.mcp.consistency :as ga-cons]
            [hive-knowledge.graph-algos.mcp.recall :as ga-recall]
            [hive-knowledge.graph-algos.mcp.impact-weighted :as ga-iw]
            [hive-knowledge.graph-algos.mcp.embeddings :as ga-embed]
            [hive-knowledge.graph-algos.mcp.link-predict :as ga-lp]
            [hive-dsl.result :refer [rescue]]
            [hive-dsl.resolve :refer [try-resolve]]))

;; =============================================================================
;; Bridge Helpers
;; =============================================================================

(defn- to-json
  "Serialize data to JSON string. Falls back to pr-str."
  [data]
  (if-let [write-str (try-resolve 'clojure.data.json/write-str)]
    (write-str data)
    (pr-str data)))

(defn- from-json
  "Parse JSON string to data. Falls back to nil."
  [s]
  (when (string? s)
    (if-let [read-str (try-resolve 'clojure.data.json/read-str)]
      (rescue nil
        (read-str s :key-fn keyword))
      nil)))

(defn- text-result
  "Wrap data as MCP text content item."
  [data]
  {:type "text" :text (to-json data)})

(defn- error-result
  "Wrap error message as MCP text content item."
  [msg]
  {:type "text" :text (to-json {:error msg})})

(defn- normalize-params
  "Coerce string keys to keywords."
  [m]
  (into {} (map (fn [[k v]] [(if (string? k) (keyword k) k) v])) m))

;; =============================================================================
;; Proxy to Core KG Handler
;; =============================================================================

;; =============================================================================
;; New Intelligence Handlers (hive-knowledge owned)
;; =============================================================================

(defn- handle-digest
  "Full KG digest: rank → cluster → bridges → synthesize.
   Params: scope, limit, digest_format"
  [params]
  (let [result (digest/full-digest {:scope (:scope params)
                                    :limit (:digest_limit params)
                                    :format (or (:digest_format params) "full")})]
    (text-result result)))

(defn- handle-diff
  "Compare two KG snapshots. Params: snapshot_a, snapshot_b, scope"
  [params]
  (let [result (yg/incremental-diff {:scope (:scope params)
                                     :snapshot-a (:snapshot_a params)
                                     :snapshot-b (:snapshot_b params)})]
    (text-result result)))

(defn- handle-rank
  "Rank nodes by connectivity + recency + confidence + access-frequency.
   Params: scope, digest_limit"
  [params]
  (let [result (digest/rank-nodes {:scope (:scope params)
                                   :limit (or (:digest_limit params) 30)})]
    (text-result {:command "rank" :nodes result :count (count result)})))

(defn- handle-cluster
  "Group nodes into thematic clusters via label propagation.
   Params: scope, digest_limit"
  [params]
  (let [result (digest/cluster-themes {:scope (:scope params)
                                       :limit (or (:digest_limit params) 20)})]
    (text-result {:command "cluster" :clusters result :count (count result)})))

(defn- handle-bridges
  "Find bridge nodes connecting different clusters.
   Params: scope, digest_limit"
  [params]
  (let [result (digest/find-bridges {:scope (:scope params)
                                     :limit (or (:digest_limit params) 10)})]
    (text-result {:command "bridges" :bridges result :count (count result)})))

(defn- handle-suggest-branch
  "Suggest VCS branch name from task context.
   Params: task_title, agent_id, scope"
  [params]
  (let [result (yg/suggest-branch-name {:task-title (:task_title params)
                                        :agent-id (:agent_id params)
                                        :scope (:scope params)})]
    (text-result result)))

(defn- handle-merge-candidates
  "Find branches ready for merge. Params: scope"
  [params]
  (let [result (yg/find-merge-candidates {:scope (:scope params)})]
    (text-result result)))

;; =============================================================================
;; VCS Handlers (resolve at runtime from hive-mcp.tools.kg)
;; =============================================================================

(defn- resolve-kg-handler
  "Resolve a handler fn from hive-mcp.tools.kg by name."
  [fn-name]
  (try-resolve (symbol "hive-mcp.tools.kg" fn-name)))

(defn- handle-vcs-proxy
  "Proxy a VCS command to the corresponding handler in hive-mcp.tools.kg."
  [handler-name params]
  (if-let [handler (resolve-kg-handler handler-name)]
    (handler params)
    (error-result (str "VCS handler not available: " handler-name))))

(defn- handle-core-kg-proxy
  "Dispatch a previously core-proxied KG command (edge / impact / stats /
   path / context / promote / reground) directly into the
   `hive-mcp.tools.kg` primitives library. Replaces the legacy round-trip
   through the retired `hive-mcp.tools.consolidated.kg` handler (MKG-P2.3) — the kg supertool
   is now the addon's single owner, with hive-mcp.tools.kg providing the
   underlying single-op handlers."
  [handler-name params]
  (if-let [handler (resolve-kg-handler handler-name)]
    (handler (normalize-params params))
    (error-result (str "Core KG handler not available: " handler-name))))

(defn- resolve-extension
  "Resolve a registered extension fn by key from hive-mcp's extension
   registry. Returns the extension fn, or nil when the registry is absent
   or the key is unregistered."
  [k]
  (when-let [get-ext (try-resolve 'hive-mcp.extensions.registry/get-extension)]
    (get-ext k)))

(defn- handle-datalog-proxy
  "Dispatch the `datalog` command to the carto datalog provider registered
   under `:carto/datalog`. Returns a graceful error-result when no provider
   is registered (carto addon absent) — never throws."
  [params]
  (if-let [handler (resolve-extension :carto/datalog)]
    (handler params)
    (error-result "carto datalog unavailable")))

(defn- handle-core-batch-proxy
  "Dispatch a previously core-proxied batch command (`batch-edge` /
   `batch-traverse`) through `hive-mcp.tools.kg.batch/run-batch` — the
   Batchable runner — via `hive-mcp.batch.cli-adapter/cli-batch-handler`.
   No more legacy `make-batch-handler` deprecation."
  [cmd-kw params]
  (let [run-batch    (try-resolve 'hive-mcp.tools.kg.batch/run-batch)
        make-handler (try-resolve 'hive-mcp.batch.cli-adapter/cli-batch-handler)]
    (if (and run-batch make-handler)
      (let [handler (make-handler {:run-fn run-batch :cmd-kw cmd-kw})]
        (handler (normalize-params params)))
      (error-result (str "Batch runner not available: batch-" (name cmd-kw))))))

;; =============================================================================
;; Semantic Subgraph Handler
;; =============================================================================

(defn- handle-subgraph-semantic
  "Extract a semantically coherent subgraph via spreading activation.
   Params: sg_query, scope, sg_seed_k, sg_damping, sg_max_nodes"
  [params]
  (if-let [extract-fn (try-resolve 'hive-knowledge.graph.subgraph/extract-subgraph)]
    (let [result (extract-fn {:query       (:sg_query params)
                              :scope       (:scope params)
                              :seed-k      (:sg_seed_k params)
                              :damping     (:sg_damping params)
                              :max-nodes   (:sg_max_nodes params)})]
      (text-result result))
    (error-result "Semantic subgraph module not available")))

(defn- handle-subgraph
  "Smart subgraph — semantic (bounded, clustered) by default.
   Pass raw=true to get the unbounded core subgraph instead.
   Params: sg_query, scope, sg_seed_k, sg_damping, sg_max_nodes, raw"
  [params]
  (if (:raw params)
    ;; raw=true → core unbounded subgraph, dispatched straight into hive-mcp.tools.kg
    (handle-core-kg-proxy "handle-kg-subgraph" (assoc params :command "subgraph"))
    ;; default → semantic subgraph (spreading activation, max 50 nodes)
    (handle-subgraph-semantic params)))

(defn- result->text
  "Convert a hive-dsl Result to MCP text-result (JSON-encoded)."
  [result]
  (if (and (map? result) (contains? result :ok))
    (text-result (:ok result))
    (text-result {:error (str (:error result)) :data (dissoc result :error)})))

(defn- handle-topic
  "Handler for `kg topic` — PPR-ranked tag query.
   Params: name (required), scope, limit, hydrate, alpha"
  [params]
  (result->text (ga-topic/handle-topic params)))

(defn- handle-ranked-traverse
  "Handler for `kg ranked-traverse` — PPR-weighted neighborhood from start_node.
   Params: start_node (required), max_depth, scope, limit, hydrate, alpha"
  [params]
  (result->text (ga-rt/handle-ranked-traverse params)))

(defn- handle-explain
  "Handler for `kg explain` — k-shortest labeled paths.
   Params: from (required), to (required), k, scope"
  [params]
  (result->text (ga-explain/handle-explain params)))

(defn- handle-connect
  "Handler for `kg connect` — minimal subgraph connecting N seeds.
   Params: seeds (required), scope"
  [params]
  (result->text (ga-connect/handle-connect params)))

(defn- handle-neighbors
  "Handler for `kg neighbors` — RWR-ranked adjacency from a seed.
   Params: id (required), limit, hydrate, alpha, scope"
  [params]
  (result->text (ga-neighbors/handle-neighbors params)))

(defn- handle-synth-run
  "Handler for `kg synth-run` — manually trigger a synth loop.
   Params: name (required, e.g. 'communities'), scope"
  [params]
  (result->text (ga-synth/handle-synth-run params)))

(defn- handle-community
  "Handler for `kg community` — community of node + members.
   Params: id (required), scope"
  [params]
  (result->text (ga-cluster/handle-cluster params)))

(defn- handle-community-list
  "Handler for `kg community-list` — all communities with sizes."
  [params]
  (result->text (ga-cluster/handle-cluster (assoc params :list? true))))

(defn- handle-gaps-list
  "Handler for `kg gaps-list` — list current pointer-gap findings."
  [params]
  (result->text (ga-gaps/handle-gaps-list params)))

(defn- handle-consistency-list
  "Handler for `kg consistency-list` — list current cycle findings."
  [params]
  (result->text (ga-cons/handle-consistency-list params)))

(defn- handle-consistency-check
  "Handler for `kg consistency-check :id <id>` — single-node cycle audit."
  [params]
  (result->text (ga-cons/handle-consistency-check params)))

;; =============================================================================
;; Graph algos V2 — X.1/X.2 surface (recall, impact-weighted,
;; community-recompute, embeddings, link-predict)
;; =============================================================================

(defn- handle-recall
  "Handler for `kg recall` — PPR structural recall over KG edges — requires :seeds.
   Maps MCP snake_case exclude_seeds → :exclude-seeds? (default true when absent).
   Params: seeds (required), limit, alpha, exclude_seeds, hydrate, scope"
  [params]
  (result->text
   (ga-recall/handle-recall
    (cond-> params
      (contains? params :exclude_seeds)
      (assoc :exclude-seeds? (:exclude_seeds params))))))

(defn- handle-impact-weighted
  "Handler for `kg impact-weighted` — PageRank-weighted blast radius.
   Maps MCP node_id → :node-id (same pattern as handle-digest's digest_limit).
   Params: node_id (required), limit, alpha, scope"
  [params]
  (result->text
   (ga-iw/handle-impact-weighted (assoc params :node-id (:node_id params)))))

(defn- handle-community-recompute
  "Handler for `kg community-recompute` — re-run community detection with
   the chosen backend. Params: algo (louvain|leiden|label-propagation,
   default louvain)"
  [params]
  (result->text (ga-cluster/handle-cluster (assoc params :recompute? true))))

(defn- handle-embeddings
  "Handler for `kg embeddings` — Node2Vec over the KG snapshot.
   Maps snake_case walks_per_node/walk_length → kebab keys.
   Params: op (compute|nearest|status, required), id (nearest), n,
   walks_per_node, walk_length, window, dim, seed.
   Guard: compute refuses graphs > 10k nodes (dense n² PPMI buffer)."
  [params]
  (result->text
   (ga-embed/handle-embeddings
    (cond-> params
      (contains? params :walks_per_node)
      (assoc :walks-per-node (:walks_per_node params))
      (contains? params :walk_length)
      (assoc :walk-length (:walk_length params))))))

(defn- handle-link-predict
  "Handler for `kg link-predict` — topology-based missing-edge suggestions
   (NEVER writes edges). Maps snake_case per_node/max_total → kebab keys.
   Params: op (for-node|all, required), id (for-node), limit, score
   (jaccard|adamic-adar|preferential-attachment), per_node, max_total.
   Guard: :all refuses graphs > 5k nodes (O(V²) sweep)."
  [params]
  (result->text
   (ga-lp/handle-link-predict
    (cond-> params
      (contains? params :per_node)
      (assoc :per-node (:per_node params))
      (contains? params :max_total)
      (assoc :max-total (:max_total params))))))

;; =============================================================================
;; Enhanced Traverse (post-filter wrapper around core traverse)
;; =============================================================================

(defn- handle-traverse-enhanced
  "Wraps core traverse with noise-reduction post-filtering.
   Proxies to core, then strips :path (unless include_paths), filters by
   exclude_relations/min_confidence, and applies limit.
   Adds :total-count for transparency when truncated."
  [{:keys [include_paths exclude_relations min_confidence limit] :as params}]
  (let [core-result (handle-core-kg-proxy "handle-kg-traverse" (assoc params :command "traverse"))
        parsed      (some-> core-result :text from-json)]
    (if (or (nil? parsed) (:error parsed))
      ;; Pass through errors unchanged
      core-result
      (let [results     (:results parsed)
            total       (count results)
            excl-set    (when (seq exclude_relations)
                          (set (map keyword exclude_relations)))
            ;; Post-filter by relation and confidence
            filtered    (cond->> results
                          excl-set       (remove #(contains? excl-set
                                                             (keyword (:relation %))))
                          min_confidence (filter #(>= (or (:confidence %) 1.0)
                                                      min_confidence)))
            filtered-count (count filtered)
            ;; Apply limit
            limited     (if (and limit (pos? limit))
                          (take limit filtered)
                          filtered)
            ;; Strip :path unless explicitly requested
            cleaned     (if include_paths
                          (vec limited)
                          (mapv #(dissoc % :path) limited))]
        (text-result (cond-> (assoc parsed
                                    :results cleaned
                                    :result-count (count cleaned))
                       (not= total (count cleaned))
                       (assoc :total-count total
                              :filtered-count filtered-count)))))))

;; =============================================================================
;; Commands owned by hive-knowledge (not proxied to core consolidated handler)
;; =============================================================================

(def ^:private addon-commands
  "Commands handled locally by hive-knowledge."
  #{"digest" "diff" "rank" "cluster" "bridges"
    "suggest-branch" "merge-candidates" "subgraph" "subgraph-semantic"
    "traverse"
    "outline" "focus" "expand" "frontier" "summarize"
    "explore" "neighborhood" "relate" "orient" "deep-explore"
    ;; Graph algos epic — sync surface (M2 + M3 + M4)
    "topic" "ranked-traverse" "explain" "connect" "neighbors"
    ;; Graph algos epic — async synth surface (M5 + M6 + M7)
    "synth-run" "community" "community-list" "gaps-list"
    "consistency-list" "consistency-check"
    ;; Graph algos V2 — X.1/X.2 surface
    "recall" "impact-weighted" "community-recompute"
    "embeddings" "link-predict"
    ;; Carto graph-native power-up — M1.2
    "datalog"
    ;; VCS commands — proxied to hive-mcp.tools.kg
    "vcs-branch" "vcs-checkout" "vcs-branches" "vcs-snapshot"
    "vcs-history" "vcs-merge" "vcs-status"
    ;; Core KG primitives — formerly proxied via consolidated.kg (mkg migration)
    "edge" "impact" "stats" "path" "context"
    "promote" "reground"
    ;; Formerly reachable only through the proxy-to-core fallback (MKG-P2.4)
    "remove-edge" "cleanup-synthetics"
    "batch-edge" "batch-traverse"})

(def ^:private addon-handlers
  {"digest"           #'handle-digest
   "diff"             #'handle-diff
   "rank"             #'handle-rank
   "cluster"          #'handle-cluster
   "bridges"          #'handle-bridges
   "suggest-branch"   #'handle-suggest-branch
   "merge-candidates"    #'handle-merge-candidates
   "subgraph"            #'handle-subgraph
   "subgraph-semantic"   #'handle-subgraph-semantic
   "traverse"         #'handle-traverse-enhanced
   "outline"          #'nav/handle-outline
   "focus"            #'nav/handle-focus
   "expand"           #'nav/handle-expand
   "frontier"         #'nav/handle-frontier
   "summarize"        #'nav/handle-summarize
   "explore"          #'nav/handle-explore
   "neighborhood"     #'nav/handle-neighborhood
   "relate"           #'nav/handle-relate
   "orient"           #'nav/handle-orient
   "deep-explore"     #'nav/handle-deep-explore
   ;; Graph algos epic — sync surface (M2 + M3 + M4)
   "topic"            #'handle-topic
   "ranked-traverse"  #'handle-ranked-traverse
   "explain"          #'handle-explain
   "connect"          #'handle-connect
   "neighbors"        #'handle-neighbors
   ;; Graph algos epic — async synth surface (M5 + M6 + M7)
   "synth-run"         #'handle-synth-run
   "community"         #'handle-community
   "community-list"    #'handle-community-list
   "gaps-list"         #'handle-gaps-list
   "consistency-list"  #'handle-consistency-list
   "consistency-check" #'handle-consistency-check
   ;; Graph algos V2 — X.1/X.2 surface
   "recall"              #'handle-recall
   "impact-weighted"     #'handle-impact-weighted
   "community-recompute" #'handle-community-recompute
   "embeddings"          #'handle-embeddings
   "link-predict"        #'handle-link-predict
   ;; Carto graph-native power-up — M1.2 (provider via :carto/datalog seam)
   "datalog"          #'handle-datalog-proxy
   ;; VCS commands — proxy to standalone handlers in hive-mcp.tools.kg
   "vcs-branch"       #(handle-vcs-proxy "handle-kg-branch" %)
   "vcs-checkout"     #(handle-vcs-proxy "handle-kg-checkout" %)
   "vcs-branches"     #(handle-vcs-proxy "handle-kg-branches" %)
   "vcs-snapshot"     #(handle-vcs-proxy "handle-kg-snapshot-id" %)
   "vcs-history"      #(handle-vcs-proxy "handle-kg-history" %)
   "vcs-merge"        #(handle-vcs-proxy "handle-kg-merge" %)
   "vcs-status"       #(handle-vcs-proxy "handle-kg-versioning-status" %)
   ;; Core KG primitives — directly into hive-mcp.tools.kg (mkg migration)
   "edge"             #(handle-core-kg-proxy "handle-kg-add-edge" %)
   "impact"           #(handle-core-kg-proxy "handle-kg-impact-analysis" %)
   "stats"            #(handle-core-kg-proxy "handle-kg-stats" %)
   "path"             #(handle-core-kg-proxy "handle-kg-find-path" %)
   "context"          #(handle-core-kg-proxy "handle-kg-node-context" %)
   "promote"          #(handle-core-kg-proxy "handle-kg-promote" %)
   "reground"         #(handle-core-kg-proxy "handle-kg-reground" %)
   ;; Formerly reachable only through the proxy-to-core fallback (MKG-P2.4)
   "remove-edge"        #(handle-core-kg-proxy "handle-kg-remove-edge" %)
   "cleanup-synthetics" #(handle-core-kg-proxy "handle-kg-cleanup-synthetics" %)
   ;; Batch commands — Batchable runner via cli-adapter (no make-batch-handler)
   "batch-edge"       #(handle-core-batch-proxy :edge %)
   "batch-traverse"   #(handle-core-batch-proxy :traverse %)})

;; =============================================================================
;; Merged Help
;; =============================================================================

(def ^:private core-commands
  "DEPRECATED — all KG commands are now handled addon-side after the
   mkg migration. Kept as empty vector so `merged-help` + `all-commands`
   call sites stay stable. `handle-kg` no longer proxies anything to core:
   a command not registered in `addon-handlers` is answered with an explicit
   unknown-command error (MKG-P2.4 retired the proxy-to-core fallback,
   after promoting cleanup-synthetics and remove-edge into `addon-handlers`)."
  [])

(def ^:private all-commands
  "Full command list: core + addon."
  (vec (sort (into core-commands (keys addon-handlers)))))

(def ^:private command-aliases
  "Deterministic aliases for common kg command-name variants (British spelling,
   singular/plural) so near-miss names resolve instead of erroring. All targets
   are addon-commands, so an aliased command always routes to a local handler."
  {"neighbour"      "neighbors"
   "neighbours"     "neighbors"
   "neighbor"       "neighbors"
   "neighbourhood"  "neighborhood"
   "neighbourhoods" "neighborhood"
   "neighborhoods"  "neighborhood"})

(defn- levenshtein
  "Edit distance between two strings — used for command 'did you mean' hints."
  [s t]
  (let [n (count t)]
    (peek
     (reduce
      (fn [prev [i sc]]
        (reduce
         (fn [cur [j tc]]
           (conj cur
                 (if (= sc tc)
                   (nth prev (dec j))
                   (inc (min (nth prev j)
                             (peek cur)
                             (nth prev (dec j)))))))
         [(inc i)]
         (map vector (range 1 (inc n)) t)))
      (vec (range (inc n)))
      (map vector (range 1 (inc (count s))) s)))))

(defn- nearest-commands
  "Up to 3 known kg commands within edit distance 2 of `cmd`, closest first —
   powers 'did you mean' hints for an unrecognised command."
  [cmd]
  (when (and cmd (seq cmd))
    (->> (conj addon-commands "help")
         (keep (fn [c] (let [d (levenshtein cmd c)] (when (<= d 2) [c d]))))
         (sort-by second)
         (take 3)
         (mapv first))))

(defn unknown-command-message
  "Pure: the explicit error text for a kg command no addon handler owns.
   `raw-cmd` is the command as the caller spelled it (nil/blank when absent);
   `near` the nearest known commands, closest first. Always names the
   offending command and always points at command=\"help\"; appends a
   'Did you mean' hint only when `near` is non-empty."
  [raw-cmd near]
  (str "Unknown kg command '" raw-cmd "'."
       (when (seq near)
         (str " Did you mean: " (apply str (interpose ", " near)) "?"))
       " Use command=\"help\" to list all commands."))

(defn- merged-help
  "Generate help listing all commands (core + addon)."
  []
  (text-result
   {:commands all-commands
    :core-commands (vec (sort core-commands))
    :addon-commands (vec (sort (keys addon-handlers)))
    :description (str "Knowledge Graph operations (supertool). "
                      "Core commands proxied to hive-mcp. "
                      "Digest/intelligence commands handled by hive-knowledge.")
    :new-commands
    {"traverse"         "Enhanced traverse — post-filters core BFS results. Params: start_node, direction, max_depth, scope, relations + limit, include_paths (default false), exclude_relations, min_confidence"
     "digest"           "Full KG digest: rank → cluster → bridges → synthesize. Params: scope, digest_limit, digest_format"
     "diff"             "Compare two KG snapshots. Params: snapshot_a, snapshot_b, scope"
     "rank"             "Score and rank nodes by connectivity, recency, confidence, access. Params: scope, digest_limit"
     "cluster"          "Group nodes into thematic clusters via label propagation. Params: scope, digest_limit"
     "bridges"          "Find bridge nodes connecting different clusters. Params: scope, digest_limit"
     "suggest-branch"   "Suggest VCS branch name from task context. Params: task_title, agent_id, scope"
     "merge-candidates"    "Find branches ready for merge. Params: scope"
     "subgraph"            "Smart semantic subgraph (default) — spreading activation, bounded ≤50 nodes, clustered with summary. Params: sg_query (required), scope, sg_seed_k, sg_damping, sg_max_nodes, raw (boolean, pass true for unbounded core subgraph)"
     "subgraph-semantic"   "Extract semantically coherent subgraph via spreading activation. Params: sg_query (required), scope, sg_seed_k, sg_damping, sg_max_nodes"
     ;; Progressive navigation
     "outline"          "Skeleton BFS — node IDs + relations + confidence only (no content). Params: start_node, direction, max_depth, min_confidence, exclude_relations"
     "focus"            "Quality-filtered BFS — prunes low-confidence and co-accessed edges. Params: start_node, direction, max_depth, min_confidence (default 0.5), exclude_relations"
     "expand"           "Single node → edges grouped by relation type. Co-accessed collapsed to count. Params: node_id, direction"
     "frontier"         "Grow tree one ring from seen set. Params: around, seen (array), min_confidence, relations"
     "summarize"        "Batch preview for node IDs — type, tags, first 2 lines. Params: ids (array)"
     ;; Composite navigation (LLM-friendly)
     "explore"          "Topic-based KG entry point — semantic search with edge counts and previews. Params: query (required), scope, limit (default 10)"
     "neighborhood"     "Rich single-node context — content + edges grouped by relation with neighbor previews. Replaces expand → summarize. Params: node_id (required), direction (default both), limit (default 15)"
     "relate"           "Connection finder — shortest path with node previews. Replaces path → summarize. Params: from_node (required), to_node (required)"
     "orient"           "Lightweight graph orientation — relation counts + top-connected hub previews. Lighter than digest. Params: scope, limit (default 10)"
     "deep-explore"     "NL query → nearest node → structural BFS with content. Single call replaces explore → focus → summarize dance. Params: query (required), max_depth (default 2), min_confidence (default 0.5), direction, scope"
     ;; Graph algos V2 — X.1/X.2 surface
     "recall"            "PPR structural recall over KG edges — requires :seeds. Multi-seed Personalized PageRank surfaces memories structurally adjacent to the seeds (edge structure, not text similarity). Params: seeds (array, required), limit (default 20), alpha, exclude_seeds (default true), hydrate (id-only|preview|full), scope"
     "impact-weighted"   "PageRank-weighted impact analysis — importance-weighted blast radius from a node (PPR-seeded), not raw BFS counts. Params: node_id (required), limit (default 15), alpha, scope"
     "community-recompute" "Re-run community detection with chosen backend, refreshing the shared community store. Params: algo (louvain|leiden|label-propagation, default louvain)"
     "embeddings"        "Node2Vec embeddings over the KG. Params: op (compute|nearest|status, required), id (for nearest), n (default 10), walks_per_node, walk_length, window, dim, seed. compute refuses graphs > 10k nodes (dense n² PPMI buffer)"
     "link-predict"      "Suggest missing KG edges via topology — suggestions only, NEVER writes. Params: op (for-node|all, required), id (for for-node), limit, score (jaccard|adamic-adar|preferential-attachment), per_node, max_total. op=all refuses graphs > 5k nodes (O(V²) sweep)"
     ;; Carto graph-native power-up — M1.2
     "datalog"          "Read-only Datalog query over the KG store. Params: datalog (EDN string, required), inputs (array, optional bindings), as-of (tx-id long or ISO 'yyyy-MM-ddTHH:mm:ssX' for time-travel), limit (default 1000). Mutating syntax (:db/add, :db.fn/*) is rejected."
     ;; VCS
     "vcs-branch"       "Create KG branch. Params: name, from"
     "vcs-checkout"     "Switch KG branch. Params: name"
     "vcs-branches"     "List all KG branches"
     "vcs-snapshot"     "Get current snapshot ID"
     "vcs-history"      "Get branch commit history. Params: limit"
     "vcs-merge"        "Merge branch/snapshot into current. Params: source"
     "vcs-status"       "Get versioning status"}}))

;; =============================================================================
;; Boundary Coercion (MCP string → typed values)
;; =============================================================================

(def ^:private coerce-schema
  "Coerce schema for KG tool params — applied at addon dispatch boundary.
   Resolves hive-dsl.coerce at runtime (no compile dep)."
  {:max_depth        [:int]
   :min_confidence   [:double]
   :confidence       [:double]
   :direction        [:enum #{:outgoing :incoming :both}]
   :force            [:boolean]
   :parallel         [:boolean]
   :relations        [:vec]
   :exclude_relations [:vec]
   :seen             [:vec]
   :ids              [:vec]
   :include_paths    [:boolean]
   :digest_limit     [:int]
   :sg_seed_k        [:int]
   :sg_max_nodes     [:int]
   :sg_damping       [:double]
   :raw              [:boolean]
   :alpha            [:double]
   :limit            [:int]
   ;; Graph algos V2 — X.1/X.2 surface
   :seeds            [:vec]
   :exclude_seeds    [:boolean]
   :hydrate          [:enum #{:id-only :preview :full :none}]
   :algo             [:enum #{:louvain :leiden :label-propagation}]
   :op               [:enum #{:compute :nearest :status :for-node :all}]
   :score            [:enum #{:jaccard :adamic-adar :preferential-attachment}]
   :n                [:int]
   :walks_per_node   [:int]
   :walk_length      [:int]
   :window           [:int]
   :dim              [:int]
   :seed             [:int]
   :per_node         [:int]
   :max_total        [:int]})

(defn- coerce-params
  "Apply boundary coercion if hive-dsl.coerce is available.
   Returns coerced params or original on failure."
  [params]
  (if-let [coerce-map (try-resolve 'hive-dsl.coerce/coerce-map)]
    (let [result (coerce-map coerce-schema params)]
      (if (:ok result)
        (:ok result)
        (do (log/debug "coercion failed:" (:message result) "field:" (:field result))
            params)))
    params))

;; =============================================================================
;; Unified Dispatch
;; =============================================================================

(defn handle-kg
  "Unified KG tool handler — every command is owned by this addon.

   Resolves command aliases (e.g. neighbour→neighbors) before dispatch. A
   command no addon handler owns is answered with an explicit unknown-command
   error naming the nearest known commands ('did you mean'); nothing is
   proxied to hive-mcp's consolidated kg handler any more (MKG-P2.4)."
  [raw-params]
  (let [{:keys [command] :as params} (-> raw-params normalize-params coerce-params)
        raw-cmd (when command (name command))
        cmd     (get command-aliases raw-cmd raw-cmd)]
    (cond
      ;; Help: merged listing
      (= cmd "help")
      (merged-help)

      ;; Addon-owned commands: handle locally
      (contains? addon-commands cmd)
      (if-let [handler (get addon-handlers cmd)]
        (try
          (handler params)
          (catch Exception e
            (log/error "kg supertool:" cmd "failed:" (ex-message e))
            (error-result (str cmd " failed: " (ex-message e)))))
        (error-result (str "No handler for command: " cmd)))

      ;; Everything else: explicit unknown-command error with nearest hints.
      :else
      (error-result (unknown-command-message raw-cmd (nearest-commands cmd))))))

;; =============================================================================
;; Tool Definition (overrides hive-mcp's core 'kg' tool via last-write-wins)
;; =============================================================================

(def tool-def
  {:name "kg"
   :consolidated true
   :description (str "Knowledge Graph operations: "
                     "traverse (walk graph, supports limit/include_paths/exclude_relations/min_confidence), "
                     "edge (add relationship), impact (find dependents), "
                     "subgraph (smart semantic extraction, bounded ≤50 nodes; pass raw=true for unbounded), stats (counts), path (shortest path), "
                     "context (node details), promote (bubble up scope), reground (verify source). "
                     "Batch: batch-edge (multiple edges), batch-traverse (multiple traversals). "
                     "Navigate: outline (skeleton BFS), focus (quality-filtered BFS), "
                     "expand (node edges grouped), frontier (grow tree one ring), summarize (batch preview). "
                     "Composite: explore (topic→nodes+edges), neighborhood (node→rich context), "
                     "relate (path+previews), orient (graph overview), deep-explore (NL→BFS+content in one call). "
                     "VCS: vcs-branch/vcs-checkout/vcs-branches/vcs-snapshot/vcs-history/vcs-merge/vcs-status. "
                     "Intelligence: digest, diff, rank, cluster, bridges, subgraph-semantic, "
                     "suggest-branch, merge-candidates. "
                     "Graph algos V2: recall (PPR structural recall over KG edges — requires :seeds), "
                     "impact-weighted (PPR blast radius from node_id), "
                     "community-recompute (algo=louvain|leiden|label-propagation), "
                     "embeddings (op=compute|nearest|status), link-predict (op=for-node|all, suggestions only). "
                     "Use command='help' to list all.")
   :inputSchema {:type "object"
                 :properties {;; Command selector
                              "command" {:type "string"
                                         :enum all-commands
                                         :description "KG operation to perform"}
                              ;; --- Core KG params (proxied) ---
                              "start_node" {:type "string"
                                            :description "Node ID to start traversal from"}
                              "direction" {:type "string"
                                           :enum ["outgoing" "incoming" "both"]
                                           :description "Edge direction for traversal"}
                              "max_depth" {:type "integer"
                                           :description "Maximum traversal/search depth"}
                              "relations" {:type "array"
                                           :items {:type "string"}
                                           :description "Relation types to follow"}
                              "scope" {:type "string"
                                       :description "Scope for filtering"}
                              "from" {:type "string"
                                      :description "Source node ID for edge"}
                              "to" {:type "string"
                                    :description "Target node ID for edge"}
                              "relation" {:type "string"
                                          :enum ["implements" "supersedes" "refines"
                                                 "contradicts" "depends-on" "derived-from" "applies-to"]
                                          :description "Relation type for edge"}
                              "confidence" {:type "number"
                                            :description "Confidence score 0.0-1.0"}
                              "node_id" {:type "string"
                                         :description "Node ID for impact/context analysis"}
                              "from_node" {:type "string"
                                           :description "Source node for path finding"}
                              "to_node" {:type "string"
                                         :description "Target node for path finding"}
                              "edge_id" {:type "string"
                                         :description "Edge ID to promote"}
                              "to_scope" {:type "string"
                                          :description "Target scope for promotion"}
                              "entry_id" {:type "string"
                                          :description "Entry ID to reground"}
                              "force" {:type "boolean"
                                       :description "Force reground even if recent"}
                              "operations" {:type "array"
                                            :items {:type "object"}
                                            :description "Array of {command, ...} objects for batch ops."}
                              "parallel" {:type "boolean"
                                          :description "Run batch operations in parallel (default: false)"}
                              ;; Versioning (vcs-*) parameters
                              "name" {:type "string"
                                      :description "Branch name for vcs-branch/vcs-checkout"}
                              "source" {:type "string"
                                        :description "Source branch or snapshot-id for vcs-merge"}
                              "limit" {:type "integer"
                                       :description "[traverse/vcs-history] Max results to return"}
                              "include_paths" {:type "boolean"
                                               :description "[traverse] Include full node paths in results (default: false)"}
                              ;; --- Addon params (intelligence) ---
                              "digest_scope" {:type "string"
                                              :description "Scope filter for digest (project-id or 'all')"}
                              "digest_limit" {:type "integer"
                                              :description "Max nodes in digest (default: 30)"}
                              "digest_format" {:type "string"
                                               :enum ["ranked" "clustered" "narrative" "full"]
                                               :description "Digest output format"}
                              "snapshot_a" {:type "string"
                                            :description "First snapshot ID for diff"}
                              "snapshot_b" {:type "string"
                                            :description "Second snapshot ID for diff (default: current)"}
                              "task_title" {:type "string"
                                            :description "Task title for branch name suggestion"}
                              "agent_id" {:type "string"
                                          :description "Agent ID for branch name prefix"}
                              ;; --- Semantic subgraph params ---
                              "sg_query" {:type "string"
                                          :description "Natural language query for semantic subgraph extraction"}
                              "sg_seed_k" {:type "integer"
                                           :description "Number of vector search seeds (default: 10)"}
                              "sg_damping" {:type "number"
                                            :description "Activation decay per hop (default: 0.85)"}
                              "sg_max_nodes" {:type "integer"
                                              :description "Hard cap on subgraph result nodes (default: 50)"}
                              "raw" {:type "boolean"
                                     :description "[subgraph] When true, bypass semantic extraction and return the raw unbounded subgraph from core (default: false)"}
                              ;; --- Progressive navigation params ---
                              "min_confidence" {:type "number"
                                                :description "Minimum confidence threshold for edge filtering (focus default: 0.5)"}
                              "exclude_relations" {:type "array"
                                                   :items {:type "string"}
                                                   :description "Relation types to exclude (focus default: [co-accessed])"}
                              "around" {:type "string"
                                        :description "Node ID to expand frontier around"}
                              "seen" {:type "array"
                                      :items {:type "string"}
                                      :description "Already-visited node IDs (for frontier)"}
                              "ids" {:type "array"
                                     :items {:type "string"}
                                     :description "Array of node IDs (for summarize)"}
                              "seeds" {:type "array"
                                       :items {:type "string"}
                                       :description "Array of node IDs (≥2) for `connect` minimal subgraph"}
                              ;; --- Composite navigation params ---
                              "query" {:type "string"
                                       :description "Natural language query (for explore)"}
                              ;; --- Graph algos V2 params (X.1/X.2) ---
                              "id" {:type "string"
                                    :description "Node ID (community / embeddings nearest / link-predict for-node / consistency-check)"}
                              "exclude_seeds" {:type "boolean"
                                               :description "[recall] Drop seed IDs from the ranked output (default: true)"}
                              "hydrate" {:type "string"
                                         :enum ["id-only" "preview" "full" "none"]
                                         :description "Hydration mode for ranked results (recall/topic/neighbors/ranked-traverse; recall default: preview)"}
                              "algo" {:type "string"
                                      :enum ["louvain" "leiden" "label-propagation"]
                                      :description "[community-recompute] Community-detection backend (default: louvain)"}
                              "op" {:type "string"
                                    :enum ["compute" "nearest" "status" "for-node" "all"]
                                    :description "Subcommand selector — embeddings: compute|nearest|status; link-predict: for-node|all"}
                              "score" {:type "string"
                                       :enum ["jaccard" "adamic-adar" "preferential-attachment"]
                                       :description "[link-predict] Ranking score (default: jaccard)"}
                              "n" {:type "integer"
                                   :description "[embeddings nearest] Number of neighbors (default: 10)"}
                              "walks_per_node" {:type "integer"
                                                :description "[embeddings compute] Random walks per node (default: 10)"}
                              "walk_length" {:type "integer"
                                             :description "[embeddings compute] Steps per walk (default: 40)"}
                              "window" {:type "integer"
                                        :description "[embeddings compute] Co-occurrence window (default: 5)"}
                              "dim" {:type "integer"
                                     :description "[embeddings compute] Embedding dimensionality (default: 64)"}
                              "seed" {:type "integer"
                                      :description "[embeddings compute] RNG seed (default: 42)"}
                              "per_node" {:type "integer"
                                          :description "[link-predict all] Top candidates kept per node (default: 5)"}
                              "max_total" {:type "integer"
                                           :description "[link-predict all] Global cap on returned candidates (default: 1000)"}
                              ;; --- Carto power-up: datalog (M1.2) ---
                              "datalog" {:type "string"
                                         :description "[datalog] EDN-encoded read-only Datalog query (e.g. '[:find ?id :where [?e :kg-edge/id ?id]]'). Mutating syntax (:db/add, :db.fn/*) is rejected."}
                              "inputs" {:type "array"
                                        :items {}
                                        :description "[datalog] Optional sequence of additional Datalog inputs bound by the query's :in clause."}
                              "as-of" {:type "string"
                                       :description "[datalog] Optional point-in-time snapshot — tx-id (long string) or ISO-8601 timestamp 'yyyy-MM-ddTHH:mm:ssX'."}}
                 :required ["command"]}
   :handler handle-kg})

(defn tool-defs
  "KG supertool definitions for IAddon registration.
   Overrides core 'kg' tool via last-write-wins in tool registry.

   A function (not a static def) so the relation-type enums resolve from the
   LIVE registry at advertisement time. Addon relations (:co-accessed,
   :projects-to) are registered during the addon's initialize! — AFTER this
   namespace loads — so a static enum would freeze at the 7 core types and
   drift from what the KG store actually accepts. Resolving here (the `tools`
   method runs post-init) keeps the advertised enum a faithful mirror of
   hive-mcp.knowledge-graph.schema/relation-types. Falls back to the static
   `tool-def` (core-7 enum) if the schema ns is somehow unresolvable.

   Also advertises the `predicate` param for OPEN :relates edges — the hybrid
   relation model (closed structural core + open :relates carrying a free-text
   predicate)."
  []
  (rescue [tool-def]
    (let [relation-names (mapv name ((requiring-resolve 'hive-mcp.knowledge-graph.schema/relation-types)))]
      [(-> tool-def
           (assoc-in [:inputSchema :properties "relation" :enum] relation-names)
           (assoc-in [:inputSchema :properties "relations" :items :enum] relation-names)
           (assoc-in [:inputSchema :properties "exclude_relations" :items :enum] relation-names)
           (assoc-in [:inputSchema :properties "predicate"]
                     {:type "string"
                      :description (str "[edge] Free-text semantic predicate for an OPEN `relates` edge "
                                        "(e.g. \"causes\", \"part-of\", \"motivates\"). Use with relation=\"relates\"; "
                                        "normalized to kebab-case; ignored for structural relations.")}))])))