;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.memory.config
  "Typed config for the IKGMem memory facade + logic-search feature flag.

   Single source of truth for: which IKGMem adapter installs at addon
   init, and whether the logic-search enrichment stage runs by default.

   Resolution priority (highest → lowest, mirrors hive-carto.cartography.config):
     caller-overrides > hive-mcp config-file > env var > defconfig :default

   The hive-mcp config-file overlay reads
   `~/.config/hive-mcp/config.edn` (or whatever `hive-mcp.config.core`
   resolves) under `:services.smart-search.*`. This keeps the env-var
   knob for ops / shell-time, AND the config-file knob for per-host
   declarative overrides. Tests inject `:overrides-fn (constantly {})`
   to skip the hive-mcp coupling.

   Env contract:
     HIVE_KGMEM_IMPL       — :datahike (production) or :inmem (test/no-deps)
                             default: :datahike
     HIVE_LOGIC_SEARCH     — bool; logic-search stage default
                             default: true (post-W3 flip,
                             an earlier design decision)
     HIVE_RERANK_USAGE     — bool; usage/recency/usefulness rerank factor
                             default: false (OFF until measured;
                             an earlier bug report)

   Config-file overlay (services.smart-search.*):
     :services.smart-search.logic-search-enabled?   — bool override
   Config-file overlay (services.kgmem.*):
     :services.kgmem.impl                            — :datahike|:inmem"
  (:require [hive-di.core :refer [defconfig env]]
            [hive-dsl.result :as r]))

(defconfig MemoryConfig
  :kgmem-impl
  (env "HIVE_KGMEM_IMPL"
       :default :datahike
       :type    :enum
       :allowed #{:datahike :inmem}
       :doc     "IKGMem adapter selected at addon init.")
  :logic-search-enabled?
  (env "HIVE_LOGIC_SEARCH"
       :default true
       :type    :bool
       :doc     "Whether smart-search/stage-logic-rerank runs by default. Per-call MCP override wins; this sets the floor.")
  :rerank-usage-enabled?
  (env "HIVE_RERANK_USAGE"
       :default false
       :type    :bool
       :doc     "Whether smart-search applies the usage/recency/usefulness factor to the merge. DEFAULT OFF: the factor is unmeasured in production."))

;; =============================================================================
;; hive-mcp config-file overlay (DIP-clean: lazy resolve, tests stub it out)
;; =============================================================================

(defn- try-resolve [sym] (r/guard Exception nil (requiring-resolve sym)))
(defn- not-blank [s] (when (and (some? s) (not (and (string? s) (= "" s)))) s))

(defn- hive-mcp-get-config [dotted-key]
  (when-let [get-val (try-resolve 'hive-mcp.config.core/get-config-value)]
    (not-blank (get-val dotted-key))))

(defn hive-mcp-overrides
  "Build the overrides map from `~/.config/hive-mcp/config.edn` under
   :services.smart-search.* and :services.kgmem.*. Single seam where
   hive-mcp coupling enters this module. Tests inject `(constantly {})`."
  []
  (cond-> {}
    (some? (hive-mcp-get-config "services.kgmem.impl"))
    (assoc :kgmem-impl (hive-mcp-get-config "services.kgmem.impl"))

    (some? (hive-mcp-get-config "services.smart-search.logic-search-enabled?"))
    (assoc :logic-search-enabled?
           (hive-mcp-get-config "services.smart-search.logic-search-enabled?"))

    (some? (hive-mcp-get-config "services.smart-search.rerank-usage-enabled?"))
    (assoc :rerank-usage-enabled?
           (hive-mcp-get-config "services.smart-search.rerank-usage-enabled?"))))

(defn resolve-memory-config
  "Resolve MemoryConfig. Returns hive-dsl Result.

   Priority: caller-overrides > hive-mcp config-file > env > :default.

   Opts: :caller-overrides (default {}), :overrides-fn (default
         `hive-mcp-overrides`), :env-fn (default System/getenv).
   Type mismatch / disallowed enum → :err (no nil-mask)."
  ([] (resolve-memory-config {}))
  ([{:keys [caller-overrides overrides-fn env-fn]
     :or   {caller-overrides {} overrides-fn hive-mcp-overrides}}]
   (let [overrides     (merge (overrides-fn) caller-overrides)
         resolver-opts (cond-> {} env-fn (assoc :env-fn env-fn))]
     (resolve-MemoryConfig overrides resolver-opts))))

(defn logic-search-enabled?
  "Resolve the logic-search-enabled? flag. Per-call `override?` wins
   over config; passing `nil` defers to config (env + file + default).
   Returns a plain boolean. Pure helper — callers do not need to deal
   with Result-wrapping."
  ([] (logic-search-enabled? nil))
  ([override?]
   (if (some? override?)
     (boolean override?)
     (let [r (resolve-memory-config)]
       (if (:ok r)
         (boolean (:logic-search-enabled? (:ok r)))
         ;; If config can't resolve (e.g. hive-mcp not on classpath),
         ;; fall back to ON — matches the post-W3 default.
         true)))))

(defn rerank-usage-enabled?
  "Resolve the rerank-usage-enabled? flag (DEFAULT OFF). Per-call `override?`
   wins over config; `nil` defers to config (env + file + default). Returns a
   plain boolean. An unresolvable config is OFF, not ON: a factor nobody
   measured must not start reordering results because the host was absent."
  ([] (rerank-usage-enabled? nil))
  ([override?]
   (if (some? override?)
     (boolean override?)
     (let [r (resolve-memory-config)]
       (if (:ok r)
         (boolean (:rerank-usage-enabled? (:ok r)))
         false)))))
