;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.projection.mcp
  "McpProjection — the `IGuardProjection` for hive-mcp's own tool dispatch.

   `harness-id` is :mcp.

   RAW SHAPE. The caller is the MCP server itself, so the vendor payload is an
   explicit context map rather than a parsed hook JSON:

     {:tool       string   the tool name (required at a tool phase)
      :input      map      the tool arguments            (optional)
      :result     any      the tool's return             (optional, :post-tool)
      :phase      keyword  defaults to :pre-tool         (optional)
      :session-id string                                 (optional)
      :agent-id   string                                 (optional)
      :role-id    keyword  the RoleCard in force         (optional)
      :cwd        string                                 (optional)}

   decode-event
     Returns a `:guard/harness :mcp` GuardEvent, or nil when `raw` is not a map
     or names a phase this projection does not map.
     Throws ex-info {:error :guard/undecodable-event} when `raw` names a TOOL
     phase without a non-blank `:tool`, or when the assembled event does not
     conform.

   encode-decision
     Identity — an in-process gate reads the GuardDecision directly.

   render-config
     {:files [] :notes [...]} — an in-process gate has nothing to install."
  (:require [clojure.string :as str]
            [hive-spi.guard.event :as ge]
            [hive-spi.guard.ports :as gp]
            [hive-guard.core.caller :as caller]
            [malli.core :as m]))

(def ^:private decodable-phases
  "The phases this projection maps. The MCP server observes its own dispatch
   and its own session/subagent starts; it cannot observe a user prompt or the
   end of a vendor's turn. A :stop is decoded only when the caller hands the
   turn it ends (`:turn {:final-text :tool-calls :prompt}`): a headless loop
   (hive-agent's bb-ling) reports its own turn end that way."
  #{:pre-tool :post-tool :session-start :subagent-start})

(defn- optional-entries
  "Identity from the strongest caller source. A stable transport caller is
   also the session when dispatch carries no harness session id. A model's
   agent_id claim never selects a session permission."
  [{:keys [session-id agent-id verified-caller-id role-id cwd] :as raw}]
  (let [{:keys [id source claimed]}
        (caller/resolve-caller {:verified-id verified-caller-id
                                :caller-id (caller/transport-caller-id raw)
                                :claimed-id agent-id})
        sid (or (when (and (string? session-id) (not (str/blank? session-id))) session-id)
                (when (contains? #{:verified :transport} source) id))]
    (cond-> {}
      sid (assoc :session/id sid)
      id (assoc :agent/id id :agent/id-source source)
      claimed (assoc :agent/claimed-id claimed)
      (keyword? role-id) (assoc :role/id role-id)
      cwd (assoc :cwd cwd))))

(defn- turn-entries
  "A headless loop's turn end (`:turn {:final-text :tool-calls :prompt}`) as
   the `:turn/*` entries `hive-knowledge.guard.question-at-stop` reads."
  [{:keys [turn]}]
  (cond-> {:turn/final-text (str (:final-text turn))
           :turn/tool-calls (vec (filter map? (:tool-calls turn)))}
    (string? (:prompt turn)) (assoc :turn/prompt (:prompt turn))))

(defn- phase-entries
  "The phase-specific GuardEvent entries for `phase` out of `raw`."
  [phase {:keys [tool input result agent-type trigger] :as raw}]
  (case phase
    :pre-tool       (cond-> {:tool/name tool}
                      (map? input) (assoc :tool/input input))
    :post-tool      (cond-> {:tool/name tool}
                      (map? input) (assoc :tool/input input)
                      (some? result) (assoc :tool/result result))
    :session-start  (cond-> {}
                      (keyword? trigger) (assoc :session/trigger trigger))
    :subagent-start (cond-> {}
                      (string? agent-type) (assoc :agent/type agent-type))
    :stop           (turn-entries raw)))

(defn ->event
  "Assemble the GuardEvent `raw` describes, or nil when it describes none.
   The decode half of the projection, exposed for direct use by a caller that
   already holds the context map. Throws as `decode-event` does."
  [raw]
  (when (map? raw)
    (let [phase (or (:phase raw) :pre-tool)]
      (when (or (contains? decodable-phases phase)
                (and (= :stop phase) (map? (:turn raw))))
        (when (and (ge/tool-phase? phase) (str/blank? (:tool raw)))
          (throw (ex-info "guard: an MCP tool phase carries no :tool name"
                          {:error :guard/undecodable-event :raw raw})))
        (try
          (ge/guard-event (merge {:guard/phase phase :guard/harness :mcp}
                                 (optional-entries raw)
                                 (phase-entries phase raw)))
          (catch Exception e
            (throw (ex-info "guard: could not decode an MCP dispatch context"
                            {:error :guard/undecodable-event :raw raw} e))))))))

(m/=> ->event [:=> [:cat :any] [:maybe :map]])

(defrecord McpProjection []
  gp/IGuardProjection

  (harness-id [_] :mcp)

  (decode-event [_ raw] (->event raw))

  (encode-decision [_ decision] decision)

  (render-config [_ _rule-set]
    {:files []
     :notes ["hive-mcp gates its own tool dispatch in process — no config to install."]}))

(defn make-projection
  "Construct the `McpProjection`."
  []
  (->McpProjection))

(m/=> make-projection [:=> [:cat] [:fn #(instance? hive_knowledge.guard.projection.mcp.McpProjection %)]])
