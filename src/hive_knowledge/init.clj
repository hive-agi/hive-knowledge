;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.init
  "Extension initializer — self-registers hive-knowledge capabilities
   into the hive-mcp extension registry at startup.

   This is the single entry point for hive-knowledge → hive-mcp integration.
   Instead of hive-mcp knowing about hive-knowledge namespaces (loader.clj),
   hive-knowledge registers itself.

   Usage (at startup):
     (require 'hive-knowledge.init)
     (hive-knowledge.init/init!)

   Or via requiring-resolve from hive-mcp:
     (when-let [init! (requiring-resolve 'hive-knowledge.init/init!)]
       (init!))

   Thread-safe, idempotent. Re-initialization replaces previous registrations.

   SOLID-S: Single Responsibility — extension registration only.
   SOLID-O: Open for extension — add new groups without modifying existing.
   CLARITY-Y: Graceful degradation — missing namespaces logged, not fatal."
  (:require [taoensso.timbre :as log]
            [hive-knowledge.lsp-inference.tools :as lsp-tools]
            [hive-knowledge.graph.digest-tools :as kg-digest-tools]
            [hive-knowledge.graph.synthetic :as synthetic]
            [hive-knowledge.basic-tools.tools :as bt-tools]
            [hive-knowledge.basic-tools.overload :as overload-tools]
            [hive-knowledge.enrichment.tools :as enrich-tools]
            [hive-knowledge.audit.tools :as audit-tools]
            [hive-knowledge.memory.tools :as mem-tools]
            [hive-knowledge.crystal.core :as crystal-core]
            [hive-knowledge.dsl.multi-hooks :as mh]
            [hive-knowledge.host.kg :as kg-schema]
            [hive-knowledge.host.degrade :as degrade]
            [hive-knowledge.host.embedding :as host-embedding]
            [hive-dsl.result :refer [rescue]]
            [hive-addon.protocol]
            [hive-addon.registry.commands :as addon-cmds]
            [malli.core :as m]
            [hive-spi.memory.ports :as ports]
            [hive-dsl.resolve :refer [try-resolve]]))

;; =============================================================================
;; Resolution Helpers
;; =============================================================================

(defn- resolve-loaded
  "The var `sym` names when its namespace is ALREADY loaded, nil otherwise.
   Never loads a namespace: for shutdown paths that must not pull in code
   that was never used."
  [sym]
  (rescue nil
    (some-> (find-ns (symbol (namespace sym)))
            (ns-resolve (symbol (name sym))))))

(defn- resolve-group
  "Resolve a group of functions from a namespace.
   Returns map of {registry-key resolved-fn} for successfully resolved fns.

   ns-sym:    namespace symbol (e.g. 'hive-knowledge.similarity)
   mappings:  seq of [fn-name-str registry-key] pairs"
  [ns-sym mappings]
  (reduce
   (fn [acc [fn-name registry-key]]
     (if-let [f (try-resolve (symbol (str ns-sym) fn-name))]
       (assoc acc registry-key f)
       (do
         (log/debug "Could not resolve" (str ns-sym "/" fn-name) "for" registry-key)
         acc)))
   {}
   mappings))

(defn- positional->keyed
  "Wrap f (keyed map) to accept positional args + optional kw-args."
  [f ks]
  (fn [& args]
    (let [positional (take (count ks) args)
          extra      (drop (count ks) args)]
      (f (merge (zipmap ks positional)
                (when (seq extra) (apply hash-map extra)))))))

;; Post-resolve adapters: {registry-key [wrapped-keys]}
;; Converts positional (apply f args) call convention from FOSS stubs
;; into keyed maps for internal functions that use destructuring.
;; NOTE: :ck/a removed — hive-mcp now passes a map directly (2026-02-12)
(def ^:private adapters
  {})

(defn- apply-adapters
  "Wrap resolved fns that need positional→keyed adaptation."
  [resolved]
  (reduce-kv
   (fn [m k ks]
     (if-let [f (get m k)]
       (assoc m k (positional->keyed f ks))
       m))
   resolved
   adapters))

;; =============================================================================
;; Runtime Bridge Functions
;; =============================================================================
;;
;; These functions lazily resolve hive-mcp implementation maps at runtime.
;; Used by crystal_hooks.clj and crystal_tools.clj to delegate to hive-mcp
;; without hard compile-time dependencies. Returns nil when hive-mcp is not
;; on the classpath, enabling graceful degradation.

(defonce ^:private impl-cache (atom {}))

(defn- cached-impl
  "Return cached impl map for key k, or build via builder-fn, cache, and return.
   Returns nil when builder-fn returns nil (hive-mcp not on classpath)."
  [k builder-fn]
  (or (get @impl-cache k)
      (when-let [impl (builder-fn)]
        (swap! impl-cache assoc k impl)
        impl)))

(defn get-kg-impl
  "Resolve KG implementation map from hive-mcp.
   Returns a map of {:add-edge fn, :check-edge-exists fn,
                     :get-edges-by-scope fn, :get-edges-by-relation fn,
                     :remove-edge fn, :update-edge-confidence fn}
   or nil when unavailable. There is deliberately no whole-graph reader
   here: bounded reads go through hive-knowledge.graph.edge-reader."
  []
  (cached-impl :kg
               (fn []
                 (when-let [add-edge (try-resolve 'hive-mcp.knowledge-graph.edges/add-edge!)]
                   {:add-edge              add-edge
                    :check-edge-exists     (fn [from to rel]
                                             (some? ((try-resolve 'hive-mcp.knowledge-graph.edges/find-edge) from to rel)))
                    :get-edges-by-scope    (try-resolve 'hive-mcp.knowledge-graph.edges/get-edges-by-scope)
                    :get-edges-by-relation (try-resolve 'hive-mcp.knowledge-graph.edges/get-edges-by-relation)
                    :remove-edge           (try-resolve 'hive-mcp.knowledge-graph.edges/remove-edge!)
                    :update-edge-confidence (try-resolve 'hive-mcp.knowledge-graph.edges/update-edge-confidence!)}))))

(defn get-crystal-impl
  "Resolve crystal scope implementation map from hive-mcp.
   Returns a map of {:scope-eligible? fn, :scope-tiers fn}
   or nil when unavailable."
  []
  (cached-impl :crystal
               (fn []
                 (when-let [eligible (try-resolve 'hive-mcp.crystal.core/scope-eligible?)]
                   {:scope-eligible? eligible
                    :scope-tiers     (try-resolve 'hive-mcp.crystal.core/scope-tiers)}))))

(defn get-duration-impl
  "Resolve duration implementation map from hive-mcp.
   Returns a map of {:shift-duration fn, :calculate-expires fn}
   or nil when unavailable."
  []
  (cached-impl :duration
               (fn []
                 (when-let [calc (try-resolve 'hive-mcp.tools.memory.duration/calculate-expires)]
                   {:calculate-expires calc
                    :shift-duration    (try-resolve 'hive-mcp.tools.memory.duration/shift-duration)}))))

(defn get-chroma-impl
  "Resolve memory implementation map from hive-mcp via the vectordb facade.
   Returns a map of {:query-entries fn, :update-entry fn,
                     :embedding-configured? fn, :cleanup-expired fn}
   or nil when unavailable.

   Resolves from hive-mcp.vectordb.facade (backend-agnostic) rather than
   hive-mcp.chroma.core directly."
  []
  (cached-impl :chroma
               (fn []
                 (when-let [query (try-resolve 'hive-mcp.vectordb.facade/query-entries)]
                   {:query-entries         query
                    :update-entry          (try-resolve 'hive-mcp.vectordb.facade/update-entry!)
                    :embedding-configured? (try-resolve 'hive-mcp.vectordb.facade/embedding-configured?)
                    :cleanup-expired       (try-resolve 'hive-mcp.vectordb.facade/cleanup-expired!)}))))

(defn get-scope-impl
  "Resolve scope implementation map from hive-mcp.
   Returns a map of {:matches-scope? fn, :make-scope-tag fn,
                     :get-current-project-id fn}
   or nil when unavailable."
  []
  (cached-impl :scope
               (fn []
                 (when-let [get-pid (try-resolve 'hive-mcp.tools.memory.scope/get-current-project-id)]
                   {:get-current-project-id get-pid
                    :make-scope-tag         (try-resolve 'hive-mcp.tools.memory.scope/make-scope-tag)
                    :matches-scope?         (try-resolve 'hive-mcp.tools.memory.scope/matches-scope?)}))))

(defn get-decay-impl
  "Resolve decay implementation map from hive-mcp.
   Returns a map of {:apply-decay fn}
   or nil when unavailable."
  []
  (cached-impl :decay
               (fn []
                 (when-let [f (try-resolve 'hive-mcp.tools.memory.decay/apply-decay!)]
                   {:apply-decay f}))))

;; =============================================================================
;; Convenience Façade Functions
;; =============================================================================
;;
;; Public wrappers that delegate through get-chroma-impl so callers don't need
;; to destructure impl maps themselves.  Used by crystal/hooks, memory tools,
;; and anything else that needs direct access.

(defn cleanup-expired!
  "Remove expired memory entries.
   Delegates to hive-mcp.vectordb.facade/cleanup-expired! via the chroma impl.
   Returns nil when the memory backend is unavailable."
  []
  (when-let [chroma (get-chroma-impl)]
    (when-let [f (:cleanup-expired chroma)]
      (f))))

(defn embedding-configured?
  "Check whether the embedding backend is configured and available.
   Returns truthy when embeddings are ready, nil/false otherwise."
  []
  (when-let [chroma (get-chroma-impl)]
    (when-let [f (:embedding-configured? chroma)]
      (f))))

(defn get-store
  "Return the active memory store instance.
   Lazily resolves hive-mcp.protocols.memory/get-store; returns nil when
   no memory backend is available."
  []
  (when-let [f (cached-impl :get-store
                            (fn [] (try-resolve 'hive-mcp.protocols.memory/get-store)))]
    (f)))

(def norms-registrar-sym
  "Where addon Datahike norms are registered: the hive-datahike addon's KG
   store, which applies them on ensure-conn!."
  'hive-datahike.kg.store/register-norms!)

(def ^:private kg-norms-path "hive_knowledge/norms/kg")

(defn resolve-norms-registrar
  "The norms registrar fn, or nil when hive-datahike is not loadable."
  []
  (try-resolve norms-registrar-sym))

(m/=> resolve-norms-registrar [:=> [:cat] [:maybe ifn?]])

(defn register-kg-norms!
  "Register this addon's Datahike norms (disc, synthetic, done-archive KG
   schema). :registered, or :degraded (counted and logged) when no registrar
   is loadable: the norms are then NOT applied."
  []
  (if-let [register! (resolve-norms-registrar)]
    (do (register! kg-norms-path) :registered)
    (do (degrade/record! :kg/norms-registrar {:symbol norms-registrar-sym
                                              :path   kg-norms-path})
        :degraded)))

(m/=> register-kg-norms! [:=> [:cat] [:enum :registered :degraded]])

(defn embed-text
  "Generate an embedding vector for the given text string through the host's
   active embedding provider (hive-knowledge.host.embedding). Returns the
   vector, or nil when no provider is configured; a nil is counted as a
   degradation, never a silent success."
  [text]
  (host-embedding/embed-text text))

;; =============================================================================
;; Extension Manifests
;; =============================================================================
;;
;; Registry keys use SHORT OPAQUE prefixes matching hive-mcp loader.clj.
;; Prefix legend (must stay in sync with loader.clj):
;;   :gs  = graph-structure     :ge  = graph-emergence
;;   :gx  = graph-xfer          :es  = enhance-score
;;   :ep  = enhance-plan        :ec  = enhance-context
;;   :cr  = context-recon       :sk  = session-kernel
;;   :dl  = data-lifecycle      :dp  = dispatch
;;   :al  = agent-loop          :dm  = dsl-macros
;;   :dv  = dsl-verbs           :dr  = dsl-response
;;   :cb  = context-budget
;;   :bx  = multi-batch         :fb  = forge-belt
;;   :ch  = crystal-hooks       :cl  = crystal-recall
;;   :ck  = crystal-tools       :da  = done-archive
;;   :la  = lsp-analysis        :sa  = structural-analysis
;;   :kd  = kg-digest            :yg  = yggdrasil-intelligence
;;   :sg  = semantic-subgraph    :va  = vector-augmented
;;   :fp  = file-provenance
;;   :bt  = basic-tools-smart    :ci  = code-index
;;   :cu  = catchup-enrichment
;;   :en  = enrichment-pipeline
;;   :px  = proximum-context      :tl  = task-timeline

;; --- Group A: Structural Similarity ---
(def ^:private group-similarity
  {:ns 'hive-knowledge.graph.similarity
   :fns [["relation-signature"        :gs/sig]
         ["neighbor-overlap"          :gs/overlap]
         ["edge-type-similarity"      :gs/edge-cmp]
         ["structural-similarity"     :gs/struct-cmp]
         ["build-signature-index"     :gs/build-idx]
         ["find-structurally-similar" :gs/find-similar]
         ["pairwise-similarity"       :gs/pairwise]
         ["find-structural-roles"     :gs/find-roles]
         ["similarity-report"         :gs/report]
         ["classify-abstraction-level"  :gs/classify]
         ["extract-knowledge-gaps"     :gs/detect-gaps]
         ["applied-knowledge-score"    :gs/applied-score]]})

;; --- Group B: Emergence Detection ---
(def ^:private group-emergence
  {:ns 'hive-knowledge.graph.emergence
   :fns [["detect-emergent-clusters" :ge/detect]
         ["create-synthetic-node!"   :ge/create-node!]
         ["detect-and-create!"       :ge/detect-create!]
         ["emergence-report"         :ge/report]]})

;; --- Group C: Cross-Pollination ---
(def ^:private group-cross-pollination
  {:ns 'hive-knowledge.graph.cross-pollination
   :fns [["cross-pollination-score"           :gx/score]
         ["cross-pollination-candidate?"      :gx/eligible?]
         ["cross-pollination-promotion-tiers" :gx/tiers]
         ;; Cross-branch pollination
         ["cross-branch-score"                :gx/branch-score]
         ["cross-branch-candidate?"           :gx/branch-candidate?]]})

;; --- Group D: Scoring (future) ---
(def ^:private group-scoring
  {:ns 'hive-knowledge.scoring
   :fns [["score-observations" :es/score]]})

;; --- Group E: Planning (future) ---
(def ^:private group-planning
  {:ns 'hive-knowledge.planning
   :fns [["generate-plan" :ep/generate]]})

;; --- Group F: Context Enrichment (future) ---
(def ^:private group-context
  {:ns 'hive-knowledge.context
   :fns [["enrich-task-context" :ec/enrich]]})

;; --- Group G: Context Reconstruction (session-kg) ---
(def ^:private group-context-reconstruction
  {:ns 'hive-knowledge.context-reconstruction
   :fns [["create-session-kg!"        :cr/create!]
         ["compress-turn!"            :cr/compress!]
         ["reconstruct-context"       :cr/reconstruct]
         ["build-compressed-messages" :cr/messages]
         ["promote-to-global!"        :cr/promote!]
         ["promotable-nodes"          :cr/promotable]
         ["session-stats"             :cr/stats]
         ["close-session!"            :cr/close!]]})

;; --- Group H: Agentic Loop Intelligence (future) ---
(def ^:private group-agentic-loop
  {:ns 'hive-knowledge.agentic-loop
   :fns [["completion-language?"    :al/completion?]
         ["select-relevant-tools"   :al/select-tools]
         ["compress-context"        :al/compress]
         ["goal-satisfaction?"      :al/goal?]
         ["should-terminate?"       :al/terminate?]
         ["evaluate-result"         :al/evaluate]
         ["select-next-tool"        :al/next-tool]
         ["run-agentic-loop"        :al/run]]})

;; --- Group I: Session KG (future) ---
(def ^:private group-session-kg
  {:ns 'hive-knowledge.session-kg
   :fns [["extract-key-facts"       :sk/facts]
         ["score-node-importance"    :sk/importance]
         ["compress-for-prompt"      :sk/compress]
         ["detect-superseded"        :sk/superseded]
         ["record-observation!"      :sk/record-obs!]
         ["record-reasoning!"        :sk/record-rsn!]
         ["reconstruct-context"      :sk/reconstruct]
         ["seed-from-global!"        :sk/seed!]]})

;; --- Group K: Dispatch Intelligence (future) ---
(def ^:private group-dispatch
  {:ns 'hive-knowledge.dispatch
   :fns [["->graph-context" :dp/graph-ctx]]})

;; =========================================================================
;; IP Migration Extension Groups (Wave 2)
;; =========================================================================
;;
;; The following groups register extension points introduced during the
;; IP migration from hive-mcp to hive-knowledge. Each key corresponds
;; to a delegate-or-noop callsite in hive-mcp that resolves via the
;; extension registry.

;; --- Group N: DSL Macros ---
(def ^:private group-dsl-macros
  {:ns 'hive-knowledge.dsl.macros
   :fns [["expand-a" :dm/a]
         ["expand-b" :dm/b]
         ["expand-c" :dm/c]
         ["expand-d" :dm/d]]})

;; --- Group O: DSL Verbs ---
(def ^:private group-dsl-verbs
  {:ns 'hive-knowledge.dsl.verbs
   :fns [["compile-verbs"         :dv/compile]
         ["compile-ops"           :dv/compile-ops]]})

;; --- Group P: DSL Response ---
(def ^:private group-dsl-response
  {:ns 'hive-knowledge.dsl.response
   :fns [["omit-fields"         :dr/omit]
         ["strip-fields"        :dr/strip]
         ["abbreviate"          :dr/abbrev]
         ["format-entry"        :dr/entry]
         ["compact-output"      :dr/compact]
         ["minimize-output"     :dr/minimal]
         ["compress-output"     :dr/compress]
         ["format-text"         :dr/text]
         ["format-content"      :dr/content]
         ["transform-batch-op"  :dr/batch-op]
         ["transform-batch-env" :dr/batch-env]]})

;; --- Group R: Context Budget ---
(def ^:private group-budget
  {:ns 'hive-knowledge.agent.budget
   :fns [["estimate-tokens"          :cb/a]
         ["truncate-to-budget"       :cb/b]
         ["allocate-ling-context"    :cb/c]
         ["allocate-unified-entries" :cb/e]]})

;; --- Group S: Context Reconstruction Extensions ---
;;
;; Separate from Group G (:cr/create! etc.) — these are the IP migration
;; callsites from hive-mcp.context.reconstruction that delegate via
;; requiring-resolve + noop fallback.
(def ^:private group-reconstruction-ext
  {:ns 'hive-knowledge.agent.reconstruction
   :fns [["fetch-ref-data"                 :cr/e]
         ["gather-kg-context"              :cr/f]
         ["compress-kg-subgraph"           :cr/g]
         ["render-compressed-context"      :cr/h]
         ["reconstruct-context"            :cr/i]
         ["catchup-refs->ref-context-opts" :cr/j]]})

;; --- Group T: Multi Batch ---
(def ^:private group-multi-batch
  {:ns 'hive-knowledge.agent.multi-batch
   :fns [["parse-ref"             :bx/a]
         ["extract-result-data"   :bx/b]
         ["resolve-ref"           :bx/c]
         ["resolve-refs-in-value" :bx/d]
         ["resolve-op-refs"       :bx/e]
         ["collect-ref-op-ids"    :bx/f]
         ["validate-ref-deps"     :bx/g]
         ["detect-cycles"         :bx/h]
         ["assign-waves"          :bx/i]
         ["execute-wave"          :bx/j]]})

;; --- Group U: Forge Belt ---
(def ^:private group-forge-belt
  {:ns 'hive-knowledge.forge.belt
   :fns [;; Predicates
         ["quenched?"           :fb/q1]
         ["has-tasks?"          :fb/q2]
         ["no-tasks?"           :fb/q3]
         ["continuous?"         :fb/q4]
         ["single-shot?"        :fb/q5]
         ;; Handlers
         ["handle-start"        :fb/h1]
         ["handle-smite"        :fb/h2]
         ["handle-survey"       :fb/h3]
         ["handle-spark"        :fb/h4]
         ["handle-end"          :fb/h5]
         ["handle-halt"         :fb/h6]
         ["handle-error"        :fb/h7]
         ;; Subscription handlers
         ["on-smite-count-change" :fb/s1]
         ["on-spark-count-change" :fb/s2]
         ;; Compilation & execution
         ["compile-belt"        :fb/compile]
         ["run-belt"            :fb/run]
         ["run-single-strike"   :fb/strike]
         ["run-continuous-belt" :fb/cont]]})

;; --- Group V: Crystal Hooks ---
(def ^:private group-crystal-hooks
  {:ns 'hive-knowledge.crystal.hooks
   :fns [["process-promotions"        :ch/a]
         ["process-decay"             :ch/b]
         ["process-cross-pollination" :ch/c]
         ["process-memory-decay"      :ch/d]
         ["handle-reinforce"          :kg.edges/reinforce]]})

;; --- Group V2: Cross-project reads (feeds :ch/c) ---
(def ^:private group-crystal-xpoll-access
  {:ns 'hive-knowledge.crystal.xpoll-access
   :fns [["handle-access" :memory.entry/accessed]]})

;; --- Group W: Crystal Recall ---
(def ^:private group-crystal-recall
  {:ns 'hive-knowledge.crystal.recall
   :fns [["detect-recall-context"  :cl/a]
         ["classify-query-intent"  :cl/b]
         ["aggregate-recalls"      :cl/c]
         ["merge-recall-histories" :cl/d]]})

;; --- Group X: Crystal Tools ---
(def ^:private group-crystal-tools
  {:ns 'hive-knowledge.crystal.tools
   :fns [["build-crystal-edges" :ck/a]]})

;; --- Group CC: Crystal Core (promotion, decay, session, summarization) ---
(def ^:private group-crystal-core
  {:ns 'hive-knowledge.crystal.core
   :fns [["calculate-promotion-score" :cc/promotion-score]
         ["should-promote?"           :cc/should-promote]
         ["should-demote?"            :cc/should-demote]
         ["calculate-decay-delta"     :cc/decay-delta]
         ["decay-candidate?"          :cc/decay-candidate]
         ["summarize-session-progress" :cc/summarize-progress]
         ["summarize-memory-activity"  :cc/summarize-memory]
         ["task-to-progress-note"      :cc/task-to-note]
         ["session-id"                 :cc/session-id]
         ["session-tag"                :cc/session-tag]
         ["extract-session-from-tags"  :cc/extract-session]
         ["record-session-start!"      :cc/record-start!]
         ["get-session-start"          :cc/get-start]
         ["reset-session-start!"       :cc/reset-start!]
         ["session-timing-metadata"    :cc/timing-meta]]})

;; --- Group Z: LSP Static Analysis Inferences ---
(def ^:private group-lsp-inference
  {:ns 'hive-knowledge.lsp-inference.core
   :fns [["protocol-graph"      :la/proto]
         ["fan-metrics"          :la/fan]
         ["cycles"               :la/cycles]
         ["dead-code"            :la/dead]
         ["purity"               :la/purity]
         ["run-inferences"       :la/run]
         ["analyze-and-infer!"   :la/sync!]]})

;; --- Group SA: Structural Analysis (rewrite-clj L1.5) ---
(def ^:private group-structural-analysis
  {:ns 'hive-shape.core
   :fns [["outline"        :sa/outline]
         ["extract-form"   :sa/form]
         ["complexity"     :sa/complexity]
         ["search-forms"   :sa/search]
         ["ns-declaration" :sa/ns]]})

;; --- Group KD: KG Digest ---
(def ^:private group-kg-digest
  {:ns 'hive-knowledge.graph.digest
   :fns [["rank-nodes"       :kd/rank]
         ["cluster-themes"   :kd/cluster]
         ["find-bridges"     :kd/bridges]
         ["synthesize-digest" :kd/synthesize]
         ["snapshot-diff"    :kd/diff]
         ["full-digest"      :kd/digest]]})

;; --- Group YG: Yggdrasil Intelligence ---
(def ^:private group-yggdrasil
  {:ns 'hive-knowledge.graph.kg-vcs
   :fns [["should-snapshot?"        :yg/should-snap?]
         ["enrich-snapshot-meta"    :yg/enrich-snap]
         ["incremental-diff"        :yg/diff]
         ["suggest-branch-name"     :yg/suggest-branch]
         ["find-merge-candidates"   :yg/merge-candidates]
         ;; Per-ling branch isolation
         ["branch-for-ling!"        :yg/branch-for-ling]
         ["merge-ling!"             :yg/merge-ling]
         ["cleanup-ling!"           :yg/cleanup-ling]
         ["checkout-ling"           :yg/checkout-ling]
         ["ling-branch-info"        :yg/ling-info]
         ["all-ling-branches"       :yg/all-ling-branches]
         ;; Merge intelligence
         ["ling-merge-strategy"     :yg/ling-merge-strategy]
         ["post-merge-enrichment"   :yg/post-merge-enrich]]})

;; --- Group SG: Semantic Subgraph Extraction ---
(def ^:private group-subgraph
  {:ns 'hive-knowledge.graph.subgraph
   :fns [["extract-subgraph" :sg/extract]]})

;; --- Group SG-Pure: Spreading Activation (pure calculation) ---
(def ^:private group-activation
  {:ns 'hive-knowledge.graph.activation
   :fns [["activate"                :sg/activate]
         ["build-weighted-adjacency" :sg/adjacency]
         ["threshold-subgraph"      :sg/threshold]
         ["label-propagation"       :sg/cluster]
         ["group-clusters"          :sg/groups]]})

;; --- Group NV: Progressive KG Navigation ---
(def ^:private group-navigate
  {:ns 'hive-knowledge.graph.navigate
   :fns [["handle-outline"       :nv/outline]
         ["handle-focus"         :nv/focus]
         ["handle-expand"        :nv/expand]
         ["handle-frontier"      :nv/frontier]
         ["handle-summarize"     :nv/summarize]
         ["handle-deep-explore"  :nv/deep-explore]]})

;; --- Group VA: Vector-Augmented Indexing ---
(def ^:private group-vector-index
  {:ns 'hive-knowledge.vector.index
   :fns [["index-entry!"    :va/index]
         ["search-similar"  :sg/seeds]
         ["reindex-all!"    :va/reindex]
         ["stats"           :va/stats]]})

;; --- Group Y: Done Archive ---
(def ^:private group-done-archive
  {:ns 'hive-knowledge.done-archive
   :fns [["archive-done-task!"      :da/archive!]
         ["query-done-tasks"        :da/query]
         ["recent-completions"      :da/recent]
         ["milestone-progress"      :da/milestone]
         ["archive-task-edge!"      :da/edge!]
         ["create-milestone!"       :da/create-milestone!]
         ["link-task-to-milestone!" :da/link-milestone!]
         ["task-count"              :da/count]
         ["healthy?"                :da/healthy?]]})

;; --- Group TL: Task Timeline (one task's history; a scope's month evolution) ---
(def ^:private group-task-timeline
  {:ns 'hive-knowledge.task-timeline.live
   :fns [["timeline"  :tl/timeline]
         ["evolution" :tl/evolution]]})

;; --- Group KA: Kanban card attachments (owned, content-addressed image copies) ---
(def ^:private group-kanban-attachments
  {:ns 'hive-knowledge.artifacts.attachments
   :fns [["store-image-live!" :ka/store]]})

;; --- Group FP: File Provenance ---
(def ^:private group-file-provenance
  {:ns 'hive-knowledge.provenance.core
   :fns [["process-file-provenance"   :ch/e]
         ["capture-file-provenance!"  :fp/capture]]})

;; --- Group BT: Basic Tools Smart (intelligent code tools) ---
(def ^:private group-basic-tools
  {:ns 'hive-knowledge.basic-tools.smart
   :fns [["smart-read-file"   :bt/smart-read]
         ["semantic-glob"      :bt/sem-glob]
         ["structural-grep"    :bt/struct-grep]
         ["code-search"        :bt/code-search]]})

;; --- Group CI: Code Index (Proximum HNSW for source code) ---
(def ^:private group-code-index
  {:ns 'hive-knowledge.vector.code-index
   :fns [["index-function!"    :ci/index-fn]
         ["index-file!"        :ci/index-file]
         ["search-code"        :ci/search]
         ["reindex-project!"   :ci/reindex]]})

;; --- Group CU: Catchup Enrichment ---
(def ^:private group-catchup-enrichment
  {:ns 'hive-knowledge.catchup.enrichment
   :fns [["catchup-enrich"               :cu/a]
         ["enrich-entries-with-kg"        :cu/b]
         ["gather-kg-insights"            :cu/c]
         ["find-co-accessed-suggestions"  :cu/d]]})

;; --- Group CU-P: Catchup Piggyback Drain ---
(def ^:private group-catchup-piggyback
  {:ns 'hive-knowledge.catchup.piggyback
   :fns [["drain!" :cu/piggyback-drain]]})

;; --- Group EN: Static Context Enrichment ---
(def ^:private group-enrichment
  {:ns 'hive-knowledge.enrichment.envelope
   :fns [["enrich!" :en/enrich]]})

;; --- Group CT: Context-for-Task (zero-LLM kanban context) ---
(def ^:private group-context-for-task
  {:ns 'hive-knowledge.kanban.context-for-task
   :fns [["context-for-task"        :ct/single]
         ["batch-context-for-tasks" :ct/batch]
         ["extract-keywords"        :ct/keywords]]})

;; --- Group KF: Auto-enriched kanban fetch (W4 — IP supertool) ---
(def ^:private group-kanban-fetch
  {:ns 'hive-knowledge.kanban.fetch
   :fns [["fetch-with-context"        :kf/single]
         ["fetch-batch-with-context"  :kf/batch]
         ["unwrap-fetch"              :kf/unwrap]]})

;; --- Group MS: Milestone Progress ---
(def ^:private group-milestone
  {:ns 'hive-knowledge.kanban.milestone
   :fns [["milestone-progress"          :ms/progress]
         ["milestone-boundary-filter"   :ms/boundary-filter]
         ["check-milestone-completion!" :ms/check-completion]]})

;; --- Group FP-Q: File Provenance Queries ---
(def ^:private group-file-provenance-query
  {:ns 'hive-knowledge.provenance.query
   :fns [["why-did-fn-change"        :fp/why-fn]
         ["what-did-decision-affect" :fp/impact]
         ["evolution-of-ns"          :fp/ns-evo]
         ;; Branch-aware queries
         ["branch-history"           :fp/branch-history]
         ["ling-contributions"       :fp/ling-contributions]]})

;; --- Group PX: Proximum Dispatch Context ---
(def ^:private group-proximum-context
  {:ns 'hive-knowledge.memory.proximum-context
   :fns [["build-dispatch-context"  :px/dispatch-context]
         ["topology-context"        :px/topology]]})

;; --- Group FP-B: Branch-Diff Provenance ---
(def ^:private group-branch-provenance
  {:ns 'hive-knowledge.provenance.capture
   :fns [["branch-diff-provenance"  :fp/branch-diff]]})

;; --- Group AU: Codebase Audit ---
(def ^:private group-audit
  {:ns 'hive-knowledge.audit.tools
   :fns [["handle-audit" :au/audit]]})

;; =============================================================================
;; All Manifests
;; =============================================================================

(def ^:private all-manifests
  [;; Original groups (A-L)
   group-similarity
   group-emergence
   group-cross-pollination
   group-scoring
   group-planning
   group-context
   group-context-reconstruction
   group-agentic-loop
   group-session-kg
   group-dispatch
   ;; IP migration groups (N-X)
   group-dsl-macros
   group-dsl-verbs
   group-dsl-response
   group-budget
   group-reconstruction-ext
   group-multi-batch
   group-forge-belt
   group-crystal-hooks
   group-crystal-xpoll-access
   group-crystal-recall
   group-crystal-tools
   group-crystal-core
   ;; Catchup enrichment (CU) + piggyback drain
   group-catchup-enrichment
   group-catchup-piggyback
   ;; Done archive (Y)
   group-done-archive
   ;; LSP static analysis inferences (Z)
   group-lsp-inference
   ;; Structural analysis via rewrite-clj (SA)
   group-structural-analysis
   ;; KG digest intelligence (KD)
   group-kg-digest
   ;; Yggdrasil VCS intelligence (YG)
   group-yggdrasil
   ;; Semantic subgraph extraction (SG)
   group-subgraph
   group-activation
   ;; Progressive KG navigation (NV)
   group-navigate
   ;; Vector-augmented indexing (VA)
   group-vector-index
   ;; Task timeline (TL)
   group-task-timeline
   ;; Kanban card attachments (KA)
   group-kanban-attachments
   ;; File-level KG provenance (FP)
   group-file-provenance
   group-file-provenance-query
   ;; Basic tools intelligence (BT) + Code index (CI)
   group-basic-tools
   group-code-index
   ;; Static context enrichment (EN)
   group-enrichment
   ;; Context-for-task (CT) + Milestone (MS) + Kanban-fetch (KF)
   group-context-for-task
   group-kanban-fetch
   group-milestone
   ;; Codebase audit (AU)
   group-audit
   ;; Proximum dispatch context (PX)
   group-proximum-context
   ;; Branch-diff provenance (FP-B)
   group-branch-provenance])

;; =============================================================================
;; Public API
;; =============================================================================

(defn init!
  "Resolve and register all hive-knowledge extensions into the hive-mcp registry.
   Thread-safe, idempotent. Called once at startup.

   Returns:
     {:registered [<registry-keys>]
      :total      <count>
      :groups     {<ns-symbol> <count-registered>}}"
  []
  (if-let [register-many! (try-resolve 'hive-mcp.extensions.registry/register-many!)]
    (let [;; Resolve all groups, tracking per-group counts
          {:keys [all-resolved group-counts]}
          (reduce
           (fn [{:keys [all-resolved group-counts]} {:keys [ns fns]}]
             (let [resolved (resolve-group ns fns)]
               {:all-resolved (merge all-resolved resolved)
                :group-counts (assoc group-counts ns (count resolved))}))
           {:all-resolved {} :group-counts {}}
           all-manifests)

          ;; Apply positional→keyed adapters where needed
          all-resolved (apply-adapters all-resolved)

          ;; Register everything atomically
          _ (when (seq all-resolved)
              (register-many! all-resolved))

          ;; Log results
          active-groups (into {} (filter #(pos? (val %)) group-counts))]

      (if (seq all-resolved)
        (log/info "hive-knowledge initialized:"
                  (count all-resolved) "extensions registered from"
                  (count active-groups) "namespaces")
        (log/debug "hive-knowledge init: no extensions resolved (namespaces not yet implemented)"))

      ;; Crystal domain constants — hive-knowledge owns these values (OCP)
      (when-let [register-crystal-config! (try-resolve 'hive-mcp.crystal.core/register-crystal-config!)]
        (register-crystal-config!
         {:recall-weights crystal-core/recall-weights
          :promotion-thresholds crystal-core/promotion-thresholds}))

      ;; Schema extensions — extension-owned params for FOSS tools (OCP)
      (when-let [register-schema! (try-resolve 'hive-mcp.extensions.registry/register-schema!)]
        (register-schema! "workflow"
                          {"max_slots"    {:type "integer"
                                           :description "Max concurrent lings for forge-strike (default: 10)"}
                           "presets"      {:type "array" :items {:type "string"}
                                           :description "Ling presets for forge-strike (default: [ling, mcp-first, saa])"}
                           "spawn_mode"   {:type "string" :enum ["vterm" "headless"]
                                           :description "Spawn mode: 'vterm' (Emacs) or 'headless' (subprocess)."}
                           "model"        {:type "string"
                                           :description "Model override for spawned lings."}
                           "vulcan_mode"  {:type "boolean"
                                           :description "KG-aware dependency filtering in survey phase."}
                           "restart"      {:type "boolean"
                                           :description "Pass true to unquench/restart the forge belt"}})
        (register-schema! "kanban"
                          {"include_depth" {:type "boolean"
                                            :description "Include KG depth info per task (default: false)"}})
        (register-schema! "kg"
                          {"digest_scope"  {:type "string"
                                            :description "Scope filter for digest (project-id or 'all')"}
                           "digest_limit"  {:type "integer"
                                            :description "Max nodes in digest (default: 30)"}
                           "digest_format" {:type "string"
                                            :enum ["ranked" "clustered" "narrative" "full"]
                                            :description "Digest output format"}
                           "snapshot_a"    {:type "string"
                                            :description "First snapshot ID for diff"}
                           "snapshot_b"    {:type "string"
                                            :description "Second snapshot ID for diff (default: current)"}
                           "task_title"    {:type "string"
                                            :description "Task title for branch name suggestion"}
                           "agent_id"      {:type "string"
                                            :description "Agent ID for branch name prefix"}
                           ;; Semantic subgraph extraction params
                           "sg_query"      {:type "string"
                                            :description "Natural language query for semantic subgraph extraction"}
                           "sg_seed_k"     {:type "integer"
                                            :description "Number of vector search seeds (default: 10)"}
                           "sg_damping"    {:type "number"
                                            :description "Activation decay per hop (default: 0.85)"}
                           "sg_max_nodes"  {:type "integer"
                                            :description "Hard cap on subgraph result nodes (default: 50)"}
                           "raw"           {:type "boolean"
                                            :description "[subgraph] When true, bypass semantic extraction and return the raw unbounded subgraph from core (default: false)"}
                           ;; Progressive navigation params
                           "min_confidence"    {:type "number"
                                                :description "Min confidence threshold for navigation (focus default: 0.5)"}
                           "exclude_relations" {:type "array" :items {:type "string"}
                                                :description "Relation types to exclude (focus default: [co-accessed])"}
                           "around"            {:type "string"
                                                :description "Node ID to expand frontier around"}
                           "seen"              {:type "array" :items {:type "string"}
                                                :description "Already-visited node IDs for frontier"}
                           "ids"               {:type "array" :items {:type "string"}
                                                :description "Node IDs for batch summarize"}})
        (log/info "hive-knowledge: registered schema extensions for workflow + kg + navigate tools"))

      ;; Scan-driven lint-config sync — observes :carto/scan-finished without
      ;; owning it. Runtime switch:
      ;; (hive-knowledge.audit.kondo-sync/set-enabled! false)
      (when-let [install-kondo-sync! (try-resolve 'hive-knowledge.audit.kondo-sync/install!)]
        (install-kondo-sync!)
        (log/debug "hive-knowledge: kondo-sync observer installed"))

      {:registered (vec (keys all-resolved))
       :total      (count all-resolved)
       :groups     active-groups})

    ;; Registry not available — hive-mcp not on classpath
    (do
      (log/warn "hive-mcp extension registry not found on classpath — skipping init")
      {:registered []
       :total      0
       :groups     {}})))

(defn registered-keys
  "Return the set of registry keys that hive-knowledge provides.
   Does not check if they are currently registered — just the manifest."
  []
  (->> all-manifests
       (mapcat :fns)
       (map second)
       set))

;; =============================================================================
;; IAddon Self-Registration (OCP — zero changes to hive-mcp)
;; =============================================================================
;;
;; hive-knowledge registers itself as an IAddon at startup via requiring-resolve.
;; hive-mcp's addon system discovers it automatically. Pure OCP.

(def ^:private schema-extensions
  "Schema extensions owned by hive-knowledge for FOSS tools."
  {"kanban"   {"include_depth" {:type "boolean"
                                :description "Include KG depth info per task (default: false)"}}
   "workflow" {"max_slots"    {:type "integer"
                               :description "Max concurrent lings for forge-strike (default: 10)"}
               "presets"      {:type "array" :items {:type "string"}
                               :description "Ling presets for forge-strike (default: [ling, mcp-first, saa])"}
               "spawn_mode"   {:type "string" :enum ["vterm" "headless" "orchestrator"]
                               :description "Spawn mode: 'vterm' (Emacs), 'headless' (subprocess), or 'orchestrator' (1 ling + Task subagents)."}
               "model"        {:type "string"
                               :description "Model override for spawned lings."}
               "vulcan_mode"  {:type "boolean"
                               :description "KG-aware dependency filtering in survey phase."}
               "restart"      {:type "boolean"
                               :description "Pass true to unquench/restart the forge belt"}}
   ;; Memory — KG edge visibility control + logic-search per-call override
   "memory"   {"include_kg"    {:type "boolean"
                                :description "[get/batch-get] Include full KG edges in response (default: false). Use kg focus/expand for graph exploration."}
               "include_superseded" {:type "boolean"
                                     :description "[search] Audit opt-in. By default an entry that a newer entry :supersedes is NEVER returned — a retracted memory is wrong, not merely low-ranked. Pass true to see the superseded history too."}
               "max_distance"  {:type "number"
                                :description "[search] Relevance floor: drop vector hits whose :distance (lower = closer, cosine distance) exceeds this value BEFORE tag/KG enrichment, so weak nearest-neighbor matches neither fill the limit nor seed expansion. The limit still caps the result; fewer rows is the intended outcome for an unrelated query. Omitted → the calibrated floor for the configured model/backend/serializer profile (config services.smart-search.relevance-floors), or no floor when that profile is uncalibrated. Hits without a numeric :distance are never dropped."}
               "logic_search"  {:type "boolean"
                                :description "[search] Per-call override for the smart-search logic-rerank stage. true → force on; false → force off; omitted → resolve via env (HIVE_LOGIC_SEARCH) and ~/.config/hive-mcp/config.edn :services.smart-search.logic-search-enabled? (default ON post-W3)."}}
   ;; KG digest + Yggdrasil intelligence params + traverse noise reduction
   "kg"       {"limit"         {:type "integer"
                                :description "[traverse] Max results to return"}
               "include_paths" {:type "boolean"
                                :description "[traverse] Include full node paths in results (default: false)"}
               "digest_scope"  {:type "string"
                                :description "Scope filter for digest (project-id or 'all')"}
               "digest_limit"  {:type "integer"
                                :description "Max nodes in digest (default: 30)"}
               "digest_format" {:type "string"
                                :enum ["ranked" "clustered" "narrative" "full"]
                                :description "Digest output format"}
               "snapshot_a"    {:type "string"
                                :description "First snapshot ID for diff"}
               "snapshot_b"    {:type "string"
                                :description "Second snapshot ID for diff (default: current)"}
               "task_title"    {:type "string"
                                :description "Task title for branch name suggestion"}
               "agent_id"      {:type "string"
                                :description "Agent ID for branch name prefix"}
               ;; Semantic subgraph extraction params
               "sg_query"      {:type "string"
                                :description "Natural language query for semantic subgraph extraction"}
               "sg_seed_k"     {:type "integer"
                                :description "Number of vector search seeds (default: 10)"}
               "sg_damping"    {:type "number"
                                :description "Activation decay per hop (default: 0.85)"}
               "sg_max_nodes"  {:type "integer"
                                :description "Hard cap on subgraph result nodes (default: 50)"}
               "raw"           {:type "boolean"
                                :description "[subgraph] When true, bypass semantic extraction and return the raw unbounded subgraph from core (default: false)"}
               ;; Progressive navigation params
               "min_confidence"    {:type "number"
                                    :description "Min confidence threshold for navigation (focus default: 0.5)"}
               "exclude_relations" {:type "array" :items {:type "string"}
                                    :description "Relation types to exclude (focus default: [co-accessed])"}
               "around"            {:type "string"
                                    :description "Node ID to expand frontier around"}
               "seen"              {:type "array" :items {:type "string"}
                                    :description "Already-visited node IDs for frontier"}
               "ids"               {:type "array" :items {:type "string"}
                                    :description "Node IDs for batch summarize"}}})

(defn- resolve-all-extensions
  "Resolve all extension groups, returning {:extensions {key fn} :groups {ns count}}."
  []
  (let [{:keys [all-resolved group-counts]}
        (reduce
         (fn [{:keys [all-resolved group-counts]} {:keys [ns fns]}]
           (let [resolved (resolve-group ns fns)]
             {:all-resolved (merge all-resolved resolved)
              :group-counts (assoc group-counts ns (count resolved))}))
         {:all-resolved {} :group-counts {}}
         all-manifests)]
    {:extensions (apply-adapters all-resolved)
     :groups (into {} (filter #(pos? (val %)) group-counts))}))

;; =============================================================================
;; Analysis Composite Contributions
;; =============================================================================

(defn- build-analysis-contributions
  "Build command contribution map for the analysis composite tool.
   Merges code supertool (4 commands) + knowledge supertool (7 commands).
   Uses wrapper lambdas through public dispatchers — handler files untouched."
  []
  (let [wrap-code      (fn [cmd] (fn [params] (bt-tools/handle-code (assoc params "command" cmd))))
        wrap-knowledge (fn [cmd] (fn [params] (lsp-tools/handle-knowledge (assoc params "command" cmd))))]
    {;; From code supertool (4 commands)
     "smart-read"      {:handler (wrap-code "smart-read")
                        :params {"path" {:type "string" :description "File path"}
                                 "offset" {:type "integer" :description "Line offset (default: 0)"}
                                 "limit" {:type "integer" :description "Max lines (default: 2000)"}}
                        :description "Enriched file read with outline + provenance + KG context"}
     "search"          {:handler (wrap-code "search")
                        :params {"query" {:type "string" :description "Search query"}
                                 "scope" {:type "string" :description "Project scope filter"}
                                 "path" {:type "string" :description "Directory to search"}
                                 "namespace" {:type "string" :description "Namespace filter"}
                                 "type" {:type "string" :description "Search type: all, text, structural, semantic, symbol"}
                                 "limit" {:type "integer" :description "Max results"}}
                        :description "Unified multi-source code search (semantic + symbol + structural + text + KG)"}
     "semantic-glob"   {:handler (wrap-code "semantic-glob")
                        :params {"query" {:type "string" :description "Natural language query"}
                                 "path" {:type "string" :description "Root directory"}
                                 "limit" {:type "integer" :description "Max results"}}
                        :description "Vector file search by natural language query"}
     "structural-grep" {:handler (wrap-code "structural-grep")
                        :params {"path" {:type "string" :description "Directory to search"}
                                 "include" {:type "string" :description "File glob pattern (default: *.clj)"}
                                 "form_type" {:type "string" :description "Form type: defn, def, defprotocol, etc."}
                                 "min_arity" {:type "integer" :description "Minimum arity"}
                                 "min_nesting" {:type "integer" :description "Minimum nesting depth"}
                                 "has_docstring" {:type "boolean" :description "Filter by docstring presence"}
                                 "private" {:type "boolean" :description "Filter by visibility"}
                                 "name_pattern" {:type "string" :description "Regex for form name"}}
                        :description "Structural form search via rewrite-clj predicates"}
     ;; From knowledge supertool (7 commands)
     "resolve"         {:handler (wrap-knowledge "resolve")
                        :params {"query" {:type "string" :description "Symbol name, namespace, or file path"}
                                 "type" {:type "string" :description "Resolution type: symbol, namespace, file"}
                                 "scope" {:type "string" :description "Project scope (default: hive-mcp)"}}
                        :description "L1 LSP + L2 graph + L3 KG symbol/ns/file resolution"}
     "navigate"        {:handler (wrap-knowledge "navigate")
                        :params {"symbol" {:type "string" :description "Symbol name to navigate"}
                                 "ns" {:type "string" :description "Namespace filter"}
                                 "scope" {:type "string" :description "Project scope"}}
                        :description "Definition + callers + callees + fan metrics + KG context"}
     "impact"          {:handler (wrap-knowledge "impact")
                        :params {"target" {:type "string" :description "Function or ns/function to analyze"}
                                 "scope" {:type "string" :description "Project scope"}
                                 "depth" {:type "integer" :description "Traversal depth (default: 2)"}}
                        :description "Change impact analysis with transitive callers + KG propagation"}
     "overview" {:handler (wrap-knowledge "overview")
                 :params {"namespace" {:type "string" :description "Namespace prefix filter"}
                          "scope" {:type "string" :description "Project scope"}}
                 :description "Structural summary: namespaces, hotspots, cycles, dead code."}
     "outline"         {:handler (wrap-knowledge "outline")
                        :params {"file" {:type "string" :description "File path for outline"}
                                 "namespace" {:type "string" :description "Namespace to outline"}
                                 "scope" {:type "string" :description "Project scope"}}
                        :description "File structural outline — forms, arities, docstrings, complexity"}
     "extract"         {:handler (wrap-knowledge "extract")
                        :params {"file" {:type "string" :description "File path"}
                                 "name" {:type "string" :description "Form name to extract"}
                                 "line" {:type "integer" :description "Line number for extraction"}
                                 "scope" {:type "string" :description "Project scope"}}
                        :description "Extract complete form body by name or line"}
     "search-forms"    {:handler (wrap-knowledge "search-forms")
                        :params {"file" {:type "string" :description "File path (single file search)"}
                                 "scope" {:type "string" :description "Project scope (multi-file search)"}
                                 "form-type" {:type "string" :description "Form type: defn, def, defprotocol, etc."}
                                 "min-arity" {:type "integer" :description "Minimum arity"}
                                 "min-nesting" {:type "integer" :description "Minimum nesting depth"}
                                 "has-docstring" {:type "boolean" :description "Filter by docstring presence"}
                                 "private" {:type "boolean" :description "Filter by visibility"}
                                 "name-pattern" {:type "string" :description "Regex for form name matching"}}
                        :description "Find forms matching structural criteria across scope"}
     ;; Codebase audit (composed health report)
     "audit"           {:handler (fn [params] (audit-tools/handle-audit params))
                        :params {"scope"        {:type "string"  :description "Project scope (project-id)"}
                                 "path"         {:type "string"  :description "Directory or file to audit"}
                                 "namespace"    {:type "string"  :description "Namespace prefix filter"}
                                 "budget"       {:type "integer" :description "Output char budget (default: 5000)"}
                                 "detectors"    {:type "string"  :description "Comma-separated: complexity,big-files,fan,dead-code,lint,cycles,impurity,god-ns"}
                                 "project_root" {:type "string"  :description "Explicit project root path"}}
                        :description "Ranked, concise codebase health report from multiple detectors"}}))

;; Tracks the active IAddon instance for health checks and shutdown.
(defonce ^:private addon-instance (atom nil))

(declare step-run-hooks step-verify-hooks)

(defn- hivemind-digest-hooks
  "The HIVEMIND digest's `:hivemind.rows/digest` transform and
   `:block/hivemind-digest` emitter, when its addon config enables it; {}
   otherwise. Contributed through `hooks` so the host deregisters them on
   shutdown. Isolated so a failure here cannot cost the rest of the hooks map."
  []
  (or (rescue nil
        (when-let [hooks (try-resolve 'hive-knowledge.hivemind.digest.addon/hooks)]
          (hooks)))
      {}))

(defn- make-addon-record
  "Create an IAddon-satisfying record for hive-knowledge.
   Reifies the standalone leaf contract hive-addon.protocol/IAddon (hive-mcp
   re-exports it identical? via shim). Returns nil if it is not on classpath."
  []
  (when (try-resolve 'hive-addon.protocol/IAddon)
    (let [state (atom {:initialized? false})]
      (reify
        hive-addon.protocol/IAddon

        (addon-id [_] "hive.knowledge")

        (addon-type [_] :native)

        (capabilities [_] #{:tools :schema :health-reporting})

        (initialize! [_ _config]
          (if (:initialized? @state)
            {:success? true :already-initialized? true}
            (let [{:keys [extensions groups]} (resolve-all-extensions)
                  register-many! (try-resolve 'hive-mcp.extensions.registry/register-many!)
                  register-schema! (try-resolve 'hive-mcp.extensions.registry/register-schema!)]
              ;; Register synthetic KG schema into the extension registry
              ;; (must happen before KG store is first accessed)
              (synthetic/register-schema!)
              ;; Register :co-accessed relation type (used by crystal, catchup, kanban enrichment)
              (kg-schema/register-relation-types! #{:contains :co-accessed})
              ;; Register Datahike norms for disc + synthetic + done-archive KG schema
              (register-kg-norms!)
              ;; Register crystal domain constants (OCP: hive-knowledge owns these values)
              (when-let [register-crystal-config! (try-resolve 'hive-mcp.crystal.core/register-crystal-config!)]
                (register-crystal-config!
                 {:recall-weights crystal-core/recall-weights
                  :promotion-thresholds crystal-core/promotion-thresholds}))
              ;; Register extension functions
              (when (and register-many! (seq extensions))
                (register-many! extensions))
              ;; Register schema extensions for FOSS tools (OCP)
              (when register-schema!
                (doseq [[tool-name props] schema-extensions]
                  (register-schema! tool-name props)))
              ;; Contribute code + knowledge commands to analysis composite (OCP).
              ;; hive-addon is a leaf lib this addon already depends on, so this
              ;; is an ordinary call, not a soft-resolve of a host namespace.
              (addon-cmds/contribute! "analysis" :hive-knowledge (build-analysis-contributions))
              (log/info "hive-knowledge: contributed 11 commands to analysis composite")
              (let [total (count extensions)
                    active-groups (into {} (filter #(pos? (val %)) groups))]
                (reset! state {:initialized? true
                               :total total
                               :groups active-groups})
                (log/info "hive-knowledge addon initialized (multiplexer):"
                          total "extensions from"
                          (count active-groups) "namespaces")
                (step-run-hooks nil)
                (step-verify-hooks nil)
                {:success? true
                 :errors []
                 :metadata {:total total :groups active-groups}}))))

        (shutdown! [_]
          (when (:initialized? @state)
            ;; Retract analysis composite contributions
            (addon-cmds/retract-all! :hive-knowledge)
            ;; Deregister extension functions
            (when-let [deregister! (try-resolve 'hive-mcp.extensions.registry/deregister!)]
              (doseq [k (keys (:extensions (resolve-all-extensions)))]
                (deregister! k)))
            ;; The host drops the hooks-map keys itself; this also stops the
            ;; digest executor and covers a by-hand install! from the REPL.
            ;; Only when the digest was ever loaded: shutdown loads nothing.
            (when-let [uninstall! (resolve-loaded 'hive-knowledge.hivemind.digest.addon/uninstall!)]
              (rescue nil (uninstall!)))
            ;; Working memory: close the store handle it opened and take
            ;; back its block, ports and subdomain (only when ever loaded).
            (when-let [uninstall! (resolve-loaded 'hive-knowledge.working-memory.addon/uninstall!)]
              (rescue nil (uninstall!)))
            (reset! state {:initialized? false}))
          nil)

        (tools [_] (-> (kg-digest-tools/tool-defs)
                       (into (mem-tools/tool-defs))
                       (into enrich-tools/tool-defs)
                       (into overload-tools/tool-defs)))
        ;; code + knowledge tools moved to analysis composite via addon-cmds/contribute!

        (excluded-tools [_] #{"read_file" "file_write" "edit" "grep" "glob_files"})

        (schema-extensions [_] schema-extensions)

        (health [_]
          (if (:initialized? @state)
            {:status :ok
             :details {:total (:total @state)
                       :groups (count (:groups @state))}}
            {:status :down
             :details {:reason "not initialized"}}))

        (hooks [_] (merge mh/contributions (hivemind-digest-hooks)))))))

;; =============================================================================
;; L1: Dependency Resolution (Abstraction Barrier)
;;
;; Declares what the pipeline needs as data. Resolution walks the registry,
;; try-resolving each symbol. Steps never call try-resolve directly — they
;; destructure resolved fns from the context map.
;;
;; Extend: (swap! dep-registry assoc :new-key 'some.ns/fn)
;; =============================================================================

;; {ctx-key → qualified-symbol}. Extend via (register-dep! :key 'ns/fn).
(defonce ^:private dep-registry
  (atom {:register!   'hive-mcp.addons.core/register-addon!
         :init!       'hive-mcp.addons.core/init-addon!
         :addon-id-fn 'hive-addon.protocol/addon-id}))

(defn register-dep!
  "Register a dependency for the addon pipeline to resolve.
   The resolved var will be available as ctx-key in pipeline steps."
  [ctx-key qualified-sym]
  {:pre [(keyword? ctx-key) (qualified-symbol? qualified-sym)]}
  (swap! dep-registry assoc ctx-key qualified-sym))

(defn- resolve-deps
  "Resolve all symbols in registry into a context map.
   Returns ctx map or nil if any dep is missing.
   Pure resolution — no side effects."
  [registry]
  (reduce-kv
   (fn [ctx k sym]
     (if-let [resolved (try-resolve sym)]
       (assoc ctx k resolved)
       (do (log/debug "Dep resolution failed:" k "→" sym)
           (reduced nil))))
   {}
   registry))

;; =============================================================================
;; L2: Pipeline Steps (each is ctx → ctx | nil)
;;
;; Required steps return nil to halt the nil-railway (some->).
;; Each step destructures what it needs from ctx, never calls try-resolve.
;; =============================================================================

(defn- step-resolve-deps
  "Resolve addon system dependencies into context."
  [ctx]
  (when-let [deps (resolve-deps @dep-registry)]
    (merge ctx deps)))

(defn- step-register
  "Register addon in addon-registry."
  [{:keys [addon register!] :as ctx}]
  (let [result (register! addon)]
    (when (:success? result)
      (assoc ctx :reg-result result))))

(defn- step-init
  "Initialize addon → :active state."
  [{:keys [addon addon-id-fn init!] :as ctx}]
  (let [result (init! (addon-id-fn addon))]
    (when (:success? result)
      (assoc ctx :init-result result))))

(defn- step-store-instance
  "Store addon instance for health/shutdown."
  [{:keys [addon] :as ctx}]
  (reset! addon-instance addon)
  ctx)

;; =============================================================================
;; Post-Init Hook Registry (OCP extension point)
;;
;; Hooks run after successful init. Failures are logged, never halt pipeline.
;; Other namespaces can register hooks at load time.
;;
;; Extend: (register-post-init-hook! :my-hook 'my.ns/setup!)
;; =============================================================================

;; Post-init hooks. Each: {:id kw, :sym qualified-symbol}.
;; Failures are logged, never halt the pipeline.
(defonce ^:private post-init-hooks
  (atom []))

(defn register-post-init-hook!
  "Register a hook to run after addon initialization.
   Hook sym should resolve to a zero-arg fn. Failures are non-halting."
  [id sym]
  {:pre [(keyword? id) (qualified-symbol? sym)]}
  (swap! post-init-hooks conj {:id id :sym sym}))

;; Default hooks
(register-post-init-hook!
 :code-index-seed
 'hive-knowledge.vector.code-index/ensure-index!)

(register-post-init-hook!
 :catchup-digest
 'hive-knowledge.agent.catchup-digest/wrap-catchup-with-digest!)

(register-post-init-hook!
 :catchup-lens
 'hive-knowledge.catchup.lens-addon/install!)


(register-post-init-hook!
 :memory-activation
 'hive-knowledge.activation.addon/install!)

(register-post-init-hook!
 :wrap-lifecycle
 'hive-knowledge.agent.wrap-lifecycle/wrap-crystallize-with-lifecycle!)

;; Distill stage (plan KG-LIFECYCLE): emergence listener + catchup block.
;; Off unless [:kg-lifecycle :distill :enabled?] is true.
(register-post-init-hook!
 :kg-distill
 'hive-knowledge.distill.live/install!)

(register-post-init-hook!
 :kanban-kg-enrichment
 'hive-knowledge.kanban.lifecycle/wrap-kanban-with-kg-enrichment!)

(register-post-init-hook!
 :done-archive-addon
 'hive-knowledge.done-archive-addon/init-done-archive-addon!)

(register-post-init-hook!
 :role-addon
 'hive-knowledge.role-addon/init-role-addon!)

;; The guard predicates. hive.guard mounts after this addon (its manifest
;; depends on hive.knowledge), so these run before it loads rules: a rule naming
;; an unregistered predicate is dropped at refresh.
(register-post-init-hook!
 :guard-host-preds
 'hive-knowledge.guard.host-preds/register-preds!)

(register-post-init-hook!
 :guard-size-preds
 'hive-guard.core.pred.size/register-preds!)

(register-post-init-hook!
 :guard-test-jvm-preds
 'hive-knowledge.guard.pred.test-jvm/register-preds!)

(register-post-init-hook!
 :guard-cold-test-preds
 'hive-knowledge.guard.pred.cold-test/register-preds!)

(register-post-init-hook!
 :guard-eval-write-preds
 'hive-knowledge.guard.pred.eval-write/register-preds!)

(register-post-init-hook!
 :guard-secret-preds
 'hive-guard.core.pred.secrets/register-preds!)

(register-post-init-hook!
 :guard-plan-preds
 'hive-knowledge.guard.pred.plan/register-preds!)

(register-post-init-hook!
 :guard-workflow-model-preds
 'hive-knowledge.guard.pred.workflow-model/register-preds!)

(register-post-init-hook!
 :guard-project-scope-preds
 'hive-knowledge.guard.pred.project-scope/register-preds!)

(register-post-init-hook!
 :guard-session-tools-preds
 'hive-knowledge.guard.pred.session-tools/register-preds!)

(register-post-init-hook!
 :guard-question-at-stop-preds
 'hive-knowledge.guard.question-at-stop/register-preds!)

;; A coordinator's turn that ends asking the human for input without having
;; raised a hive ask. Registers the
;; predicate and the :stop enricher; the rule itself reaches memory through its
;; guard-rule block, in shadow mode.
(register-post-init-hook!
 :guard-idle-on-human-preds
 'hive-knowledge.guard.idle-on-human/register-preds!)

(register-post-init-hook!
 :guard-shell-search-preds
 'hive-knowledge.guard.pred.shell-search/register-preds!)

(register-post-init-hook!
 :guard-scope-indexed-preds
 'hive-knowledge.guard.pred.scope-indexed/register-preds!)

(register-post-init-hook!
 :guard-umbrella-worktree-preds
 'hive-knowledge.guard.pred.umbrella-worktree/register-preds!)

(register-post-init-hook!
 :guard-broad-kill-preds
 'hive-knowledge.guard.pred.broad-kill/register-preds!)

(register-post-init-hook!
 :memory-read-interceptors
 'hive-knowledge.agent.memory-interceptors/register-interceptors!)

(register-post-init-hook!
 :sealing-memory-writes
 'hive-knowledge.memory.tools/install-sealing-write-handler!)

;; A guard-rule entry edited on ANY path (core's own edit handler included)
;; refreshes the live guard.
(register-post-init-hook!
 :guard-rule-write-refresh
 'hive-knowledge.memory.tools/install-guard-refresh-listener!)


(register-post-init-hook!
 :contracts-providers
 'hive-knowledge.contracts-provider/register-providers!)

(register-post-init-hook!
 :smart-search-enrichment
 'hive-knowledge.memory.smart-search/register!)

(register-post-init-hook!
 :kgmem-default
 'hive-knowledge.memory.kgmem/install-default!)

;; Artifact registry verbs: memory command="artifact register|list|verify|reap"
;;.
(register-post-init-hook!
 :tool-artifact-verbs
 'hive-knowledge.artifacts.addon/install!)

;; Working memory: memory command="workspace put|get|delta|settle|abandon|activate"
;; plus the ---WORKSPACE--- block. With no
;; store configured at [:services :working-memory] it installs nothing and
;; answers {:status :no-store}.
(register-post-init-hook!
 :working-memory
 'hive-knowledge.working-memory.addon/install!)

;; Tool-friction: memory command=friction / friction-list + :tool-friction
;; catchup block (plan 20261001115412-538535fc).
(register-post-init-hook!
 :tool-friction
 'hive-knowledge.friction.addon/install!)

;; Findings: memory command=finding / finding-resolve / finding-list
;; (run-spine an earlier bug report, slice F1).
(register-post-init-hook!
 :findings
 'hive-knowledge.findings.addon/install!)

;; Memory types of the agentic run ledger + artifact registry: evidence,
;; sighting, fixture-record, artifact get real definitions (an earlier design decision, point 5) instead of the auto-registered default.
(register-post-init-hook!
 :artifact-memory-types
 'hive-knowledge.artifacts.memory-types/install!)

(defn- step-run-hooks
  "Run registered post-init hooks. Non-halting — errors are logged."
  [ctx]
  (doseq [{:keys [id sym]} @post-init-hooks]
    (try
      (require (symbol (namespace sym)))
      ((resolve sym))
      (catch Exception e
        (log/debug "Post-init hook" id "skipped:" (.getMessage e)))))
  ctx)

(defn- step-verify-hooks
  "Verify critical hooks were applied. Logs warnings for unapplied hooks.
   Non-halting — always returns ctx."
  [ctx]
  (try
    (let [checks
          [;; Memory read interceptors (replaces memory-tracking + carto-filter wrap-var! hooks)
           (when-let [f (try-resolve 'hive-knowledge.agent.memory-interceptors/interceptors-applied?)]
             [:memory-read-interceptors (f)])
           ;; Wrap lifecycle (manual check)
           [:wrap-lifecycle
            {:lifecycle-wrapped?
             (boolean
              (when-let [v (try-resolve 'hive-mcp.tools.crystal/handle-wrap-crystallize)]
                (get (meta @v) :hive-knowledge.agent.wrap-lifecycle/lifecycle-wrapped?)))}]]]
      (doseq [[hook-group status] (remove nil? checks)]
        (let [unapplied (into {} (filter (comp false? val) status))]
          (if (seq unapplied)
            (log/warn "hook verification:" hook-group "unapplied:" (keys unapplied))
            (log/info "hook verification:" hook-group "all applied")))))
    (catch Exception e
      (log/debug "hook verification failed:" (.getMessage e))))
  ctx)

;; =============================================================================
;; L3: Orchestration (some-> nil-railway)
;; =============================================================================

(defn- step-format-result
  "Format pipeline context into the return value for init-as-addon!."
  [ctx]
  (let [extensions (resolve-all-extensions)]
    (log/info "hive-knowledge addon pipeline complete" (:init-result ctx))
    {:registered (vec (keys (:extensions extensions)))
     :total (get-in (:init-result ctx) [:metadata :total] 0)
     :groups (get-in (:init-result ctx) [:metadata :groups] {})}))

(defn- run-addon-pipeline!
  "Execute addon initialization pipeline.
   Nil-railway: any required step returning nil halts the chain.

   Flow: resolve-deps -> register -> init -> store -> format
   (post-init hooks + verify run inside the addon's initialize!)."
  [initial-ctx]
  (some-> initial-ctx
          step-resolve-deps
          step-register
          step-init
          step-store-instance
          step-format-result))

(defn addon-ctor
  "Pure constructor for the `hive.knowledge` IAddon - (config -> IAddon | nil).
   The mounter (hive-addon.mount) resolves this via :addon/init-fn; the host
   then drives register!/initialize!. Returns nil when the IAddon protocol is
   absent from the classpath (graceful). Additive: the zero-arg self-registering
   `init-as-addon!` path remains for the current hive-mcp loader."
  [_config]
  (make-addon-record))

(defn init-as-addon!
  "Register hive-knowledge as an IAddon. Pure OCP — no hive-mcp changes needed.
   Falls back to legacy init! if addon system is unavailable.

   Pipeline: make-addon → resolve-deps → register → init → store → hooks
   Nil-railway (some->) short-circuits on any step failure."
  []
  (or (some-> (make-addon-record)
              (as-> addon (run-addon-pipeline! {:addon addon})))
      (do (log/debug "IAddon unavailable, falling back to legacy init!")
          (init!))))

(defn get-addon-instance
  "Return the current IAddon instance, or nil if not initialized via addon path."
  []
  @addon-instance)

;; =============================================================================
;; Contracts
;; =============================================================================
;;
;; The impl bridges resolve hive-mcp vars lazily: each returns its documented
;; key set of resolved fns (a key may hold nil when that one var is absent),
;; or nil when the anchoring var is not on the classpath.

(def ^:private Resolved
  [:maybe [:fn {:gen/return identity :error/message "should be callable"} ifn?]])

(defn- impl-map [& ks]
  [:maybe (into [:map {:closed true}] (map (fn [k] [k Resolved])) ks)])

(def ^:private Addon
  [:fn {:error/message "should satisfy hive-addon.protocol/IAddon"
        :gen/fmap (fn [_] (make-addon-record)) :gen/schema :nil}
   #(satisfies? hive-addon.protocol/IAddon %)])

(def InitResult
  "init!'s registration report; init-as-addon!'s pipeline answers the same keys."
  [:map [:registered [:vector :keyword]] [:total nat-int?] [:groups [:map-of :symbol pos-int?]]])

(def ^:private MemoryStore
  [:fn {:error/message "should satisfy hive-spi.memory.ports/IMemoryStore"
        :gen/schema :nil :gen/fmap (fn [_] nil)}
   #(satisfies? ports/IMemoryStore %)])

(def ^:private Embedding
  "An embedding vector: a float array or a number sequence."
  [:or [:fn {:error/message "should be a float array"} #(instance? (Class/forName "[F") %)]
   [:sequential number?]])

;; The facades answer the host fn's value, or nil with no host. Their value
;; domains are the host's own contracts (hive-mcp.vectordb.facade,
;; hive-mcp.protocols.memory/get-store), restated here.
(m/=> cleanup-expired! [:=> [:cat] [:maybe [:or :int [:map-of :any :any]]]])
;; embedding-configured?: the docstring promises only truthy-or-nil/false and
;; the value is the host chroma fn's own, so any value is in range.
(m/=> embedding-configured? [:=> [:cat] :any])
(m/=> get-store [:=> [:cat] [:maybe MemoryStore]])
(m/=> embed-text [:=> [:cat [:maybe :string]] [:maybe Embedding]])
(m/=> init-as-addon! [:=> [:cat] InitResult])

(m/=> get-kg-impl [:=> [:cat] (impl-map :add-edge :check-edge-exists :get-edges-by-scope
                                        :get-edges-by-relation :remove-edge :update-edge-confidence)])
(m/=> get-crystal-impl [:=> [:cat] (impl-map :scope-eligible? :scope-tiers)])
(m/=> get-duration-impl [:=> [:cat] (impl-map :calculate-expires :shift-duration)])
(m/=> get-chroma-impl [:=> [:cat] (impl-map :query-entries :update-entry :embedding-configured? :cleanup-expired)])
(m/=> get-scope-impl [:=> [:cat] (impl-map :get-current-project-id :make-scope-tag :matches-scope?)])
(m/=> get-decay-impl [:=> [:cat] (impl-map :apply-decay)])
(m/=> registered-keys [:=> [:cat] [:set :keyword]])
(m/=> init! [:=> [:cat] InitResult])
(m/=> register-dep! [:=> [:cat :keyword :qualified-symbol] [:map-of :keyword :qualified-symbol]])
(m/=> register-post-init-hook! [:=> [:cat :keyword :qualified-symbol]
                                [:vector [:map [:id :keyword] [:sym :qualified-symbol]]]])
(m/=> addon-ctor [:=> [:cat :any] [:maybe Addon]])
(m/=> get-addon-instance [:=> [:cat] [:maybe Addon]])