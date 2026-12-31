;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.memory.tools
  "Memory supertool — overrides hive-mcp's core 'memory' tool via last-write-wins.

   Intercepts `get` and `batch-get` to strip KG edges from responses by default.

   Intercepts `add`, `batch-add`, `edit` and `batch-edit`: a guard-rule entry
   is pinned to permanent, then the write goes through the seal's prepare
   (hive.cloak, reached through hive-knowledge.host.cloak), so sealed content
   reaches core as ciphertext. Every other command, the cloak addon's
   deprecated seal spellings included, is proxied to core.

   Problem: core get/batch-get inline full KG edge objects (20+ derived-from edges
   with 10 fields each), ballooning responses to 10K-133K chars.
   Solution: strip :kg_outgoing/:kg_incoming unless `include_kg: true`.

   Same addon supertool pattern as graph/digest_tools.clj."
  (:require [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-dsl.result :as r :refer [rescue]]
            [hive-knowledge.host.cloak :as cloak]
            [hive-knowledge.memory.guard-pin :as guard-pin]
            [hive-knowledge.memory.guard-refresh :as guard-refresh]
            [hive-dsl.resolve :refer [try-resolve]]))

;; =============================================================================
;; Bridge Helpers
;; =============================================================================

(defn- to-json [data]
  (if-let [write-str (try-resolve 'clojure.data.json/write-str)]
    (write-str data)
    (pr-str data)))

(defn- from-json [s]
  (when (string? s)
    (if-let [read-str (try-resolve 'clojure.data.json/read-str)]
      (rescue nil
        (read-str s :key-fn keyword))
      nil)))

(defn- text-result [data]
  {:type "text" :text (to-json data)})

(defn- error-result [msg]
  {:type "text" :text (to-json {:error msg})})

(defn- normalize-params [m]
  (into {} (map (fn [[k v]] [(if (string? k) (keyword k) k) v])) m))

;; =============================================================================
;; Proxy to Core Memory Handler
;; =============================================================================

(defn- proxy-to-core
  "Delegate a command to hive-mcp's consolidated memory handler."
  [params]
  (if-let [handle-memory (try-resolve 'hive-mcp.tools.consolidated.memory/handle-memory)]
    (handle-memory (normalize-params params))
    (error-result "Core memory handler not available")))

;; =============================================================================
;; KG Edge Stripping
;; =============================================================================

(defn- strip-kg-edges
  "Remove :kg_outgoing and :kg_incoming from a memory entry map."
  [entry]
  (dissoc entry :kg_outgoing :kg_incoming))

(defn- handle-get-clean
  "Get memory entry, stripping KG edges unless include_kg is true."
  [{:keys [include_kg] :as params}]
  (let [core-result (proxy-to-core (assoc params :command "get"))
        parsed      (some-> core-result :text from-json)]
    (if (or include_kg (nil? parsed) (:error parsed))
      core-result
      (text-result (strip-kg-edges parsed)))))

(defn- handle-batch-get-clean
  "Batch-get memory entries, stripping KG edges unless include_kg is true."
  [{:keys [include_kg] :as params}]
  (let [core-result (proxy-to-core (assoc params :command "batch-get"))
        parsed      (some-> core-result :text from-json)]
    (if (or include_kg (nil? parsed) (:error parsed))
      core-result
      (text-result (update parsed :entries #(mapv strip-kg-edges %))))))

;; =============================================================================
;; Sealing writes
;; =============================================================================

(defn- core-json
  "Run a core command. Result<parsed JSON>, or err carrying core's message."
  [params]
  (let [res    (proxy-to-core params)
        parsed (from-json (:text res))]
    (cond
      (:isError res)                      (r/err :memory/core-error {:message (str (:text res))})
      (and (map? parsed) (:error parsed)) (r/err :memory/core-error {:message (str (:error parsed))})
      (nil? parsed)                       (r/err :memory/core-error {:message "core returned no JSON"})
      :else                               (r/ok parsed))))

(defn- core-get-entry [id]
  (let [res (core-json {:command "get" :id id})]
    (if (and (r/err? res) (str/includes? (str/lower-case (str (:message res))) "not found"))
      (r/ok nil)
      res)))

(defn- result->error [res]
  (error-result (or (:message res) (str (:error res)))))

(defn- with-pin-note
  "Core's write response, with a `duration_pinned` note when a guard-rule
   entry's requested duration was overridden to permanent."
  [core-result pins]
  (let [parsed (when (seq pins) (some-> core-result :text from-json))]
    (if (map? parsed)
      (text-result (assoc parsed :duration_pinned
                          {:duration "permanent"
                           :requested (mapv #(cond-> {:requested (:requested %)}
                                               (:index %) (assoc :index (:index %)))
                                            pins)
                           :note "guard-rule entries are always permanent: an expiring rule silently stops firing."}))
      core-result)))

(defn- sealing-write
  "Handler that runs params through `prepare` over the seal's deps, then
   forwards them to core. A seal failure never falls back to a plaintext
   write. Duration-pin markers left by `prepare` are stripped before core
   sees them and reported back."
  [prepare]
  (fn [params]
    (let [res (r/let-ok [deps (cloak/seal-deps)] (prepare deps params))]
      (if (r/ok? res)
        (let [[out pins] (guard-pin/take-pins (:ok res))]
          (with-pin-note (proxy-to-core out) pins))
        (result->error res)))))

(defn- refresh-guard!
  "Default `:on-guard-rule-written!` port: the live guard re-reads its rule
   sources. Resolved lazily, like core, so this namespace stays a leaf over
   the guard addon; absent addon = nothing to refresh."
  []
  (when-let [refresh! (try-resolve 'hive-knowledge.guard.addon/refresh!)]
    (refresh!)))

(def ^:private guard-refresh-ports
  "Ports for the guard-rule write hook (hive-knowledge.memory.guard-refresh)."
  {:deps-fn                (fn [] {:get-entry core-get-entry})
   :parse                  from-json
   :on-guard-rule-written! refresh-guard!})

(defn- rule-aware-write
  "The sealing write for `command`, refreshing the guard after a successful
   write that names a guard-rule entry, so the rule arms without a manual
   `refresh!`."
  [command prepare]
  (guard-refresh/refreshing guard-refresh-ports command (sealing-write prepare)))

(def ^:private intercepted-handlers
  "Core commands this supertool wraps before proxying them to core."
  {"get"        handle-get-clean
   "batch-get"  handle-batch-get-clean
   ;; Guard-rule entries are pinned to permanent BEFORE sealing (the block
   ;; is still readable there): an expiring rule silently disarms.
   "add"        (rule-aware-write "add" guard-pin/prepare-add)
   "edit"       (rule-aware-write "edit" guard-pin/prepare-edit)
   "batch-add"  (rule-aware-write "batch-add" guard-pin/prepare-batch-add)
   "batch-edit" (rule-aware-write "batch-edit" guard-pin/prepare-batch-edit)})

;; =============================================================================
;; Coercion
;; =============================================================================

(def ^:private coerce-schema
  {:include_kg [:boolean]})

(defn- coerce-params [params]
  (if-let [coerce-map (try-resolve 'hive-dsl.coerce/coerce-map)]
    (let [result (coerce-map coerce-schema params)]
      (if (:ok result) (:ok result) params))
    params))

;; =============================================================================
;; Unified Dispatch
;; =============================================================================

(defn handle-memory
  "Unified memory handler: wraps the commands in `intercepted-handlers` and
   proxies everything else to core."
  [raw-params]
  (let [{:keys [command] :as params} (-> raw-params normalize-params coerce-params)
        cmd     (when command (name command))
        handler (get intercepted-handlers cmd)]
    (if handler
      (try
        (handler params)
        (catch Exception e
          (log/error "memory supertool:" cmd "failed:" (ex-message e))
          (error-result (str cmd " failed: " (ex-message e)))))
      (try
        (proxy-to-core raw-params)
        (catch Exception e
          (log/error "memory supertool proxy failed:" (ex-message e))
          (error-result (str "proxy to core memory failed: " (ex-message e))))))))

(defn install-sealing-write-handler!
  "Route hive-mcp's `:memory-write` event effect through the sealing `add`,
   so writes the system makes on its own (wrap, hooks) obey the seal policy
   as tool calls do. Returns true when core exposes the seam."
  []
  (if-let [install (try-resolve 'hive-mcp.events.effects.memory/set-memory-write-handler!)]
    (let [sealing-add (get intercepted-handlers "add")]
      (install (fn [params] (sealing-add (assoc (normalize-params params) :command "add"))))
      true)
    false))

(def guard-refresh-listener-key
  "Key the guard-rule refresh listener is registered under in hive-mcp's
   write-events."
  ::guard-rule-refresh)

(defn install-guard-refresh-listener!
  "Register a hive-mcp write-events listener that refreshes the live guard
   after every add or edit of a guard-rule entry, on whichever path the write
   took (an earlier bug report: core's own edit handler never
   reached `rule-aware-write`). The refresh runs on a future, off the
   writer's thread. Returns true when core exposes the seam."
  []
  (if-let [register! (try-resolve 'hive-mcp.events.write-events/register-listener!)]
    (do (register! guard-refresh-listener-key
                   (guard-refresh/write-listener
                    {:on-guard-rule-written! refresh-guard!
                     :run!                   (fn [f] (future (f)) nil)}))
        true)
    false))

;; =============================================================================
;; Tool Definition — dynamically extends core schema
;; =============================================================================

(defn- core-tool-defs
  "Resolve core memory tool-defs at runtime.
   Prefers core's advertisement-time FN (registry-backed `relation` enum +
   `predicate`); falls back to the static def on older cores."
  []
  (if-let [f (try-resolve 'hive-mcp.tools.consolidated.memory/tool-defs)]
    (f)
    (when-let [td (try-resolve 'hive-mcp.tools.consolidated.memory/tool-def)]
      [@td])))

(def ^:private seal-properties
  {"sealed"       {:type "boolean"
                   :description "[add/edit/batch-add/batch-edit] Store content as ciphertext; readable only via `cloak reveal`. Tags in the configured sealed topics are sealed regardless of this flag. Needs the hive.cloak addon."}
   "hint"         {:type "string"
                   :description "[add/edit] One PLAINTEXT line stored beside sealed content so it can be found. Never put the secret here."}
   "content_file" {:type "string"
                   :description "[add/edit] Read the content to seal from this file (implies sealed). Lets a human seal text no model has seen."}})

(defn- merge-property
  "A tool-schema property core declares and one this addon adds under the
   same name: enums united and descriptions joined, so neither command loses
   its values."
  [core ours]
  (cond-> (merge core ours)
    (or (:enum core) (:enum ours))
    (assoc :enum (vec (distinct (concat (:enum core) (:enum ours)))))

    (and (:description core) (:description ours))
    (assoc :description (str (:description core) " " (:description ours)))))

(defn- extend-core
  [core]
  (-> core
      (assoc :handler handle-memory)
      (assoc-in [:inputSchema :properties "include_kg"]
                {:type "boolean"
                 :description "[get/batch-get] Include full KG edges in response (default: false). Use kg focus/expand for graph exploration."})
      (update-in [:inputSchema :properties] #(merge-with merge-property % seal-properties))
      (update :description str " Sealed memories: search finds them by hint and tags, but their content stays ciphertext. Write sealed with add sealed=true (hint, content_file). Everything else about sealing (unlock, reveal, enclaves, sealed KG edges, project privacy) is the `cloak` tool.")))

(defn tool-defs
  "Memory supertool definitions for IAddon registration.
   Overrides core 'memory' via last-write-wins in the tool registry.

   A function (not a static def): core's `relation` enum is registry-backed
   and only resolves post-`initialize!`, so snapshotting it at ns-load would
   re-freeze it.

   Contributes NOTHING when core is absent: `extend-core` applied to an empty
   map yields a tool-def with a schema and no :name, which is worse than
   absent because it reaches a model."
  []
  (mapv extend-core (or (core-tool-defs) [])))
