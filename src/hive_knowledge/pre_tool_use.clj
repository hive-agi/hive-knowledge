(ns hive-knowledge.pre-tool-use
  "PreToolUse hook infrastructure for intercepting tool calls before execution.

   Provides a protocol-based hook system where implementations can approve or
   deny tool invocations. Used by the FSM-enforced contract system to ensure
   coordinator/ling role separation at the structural level.

   Architecture:
   - IPreToolHook protocol: implementors check tool eligibility
   - Hook registry: atom holding vector of hook instances
   - run-pre-tool-checks: short-circuits on first denial (fail-fast)

   Design decisions:
   - D1: Hook at tool-execution level (not FSM predicate) — covers non-FSM paths
   - D4: Fail-fast rejection with error message — not silent filtering
   - Short-circuit on first denial for efficiency (no wasted checks)

   See also:
   - hive-mcp.hooks.core — Event-driven lifecycle hooks (complementary system)
   - Plan: 20260211223338-197444a5 (FSM-Enforced Agent Role Contracts)"
  (:require [taoensso.timbre :as log]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; IPreToolHook Protocol
;; =============================================================================

(defprotocol IPreToolHook
  "Protocol for pre-tool-use authorization hooks.

   Implementors inspect a tool invocation and return an allow/deny verdict.
   Each hook receives:
   - tool-name: String identifying the MCP tool being invoked
   - params:    Map of tool parameters from the client
   - context:   Map of execution context (agent role, phase, budget, etc.)

   Return value contract:
     {:allowed true}                          — tool call proceeds
     {:allowed false :reason \"explanation\"}  — tool call is rejected

   Implementations should be fast (no I/O) since they run synchronously
   on every tool invocation."

  (pre-tool-check [this tool-name params context]
    "Check whether a tool invocation should be allowed.

     Arguments:
     - this:      Hook instance (may carry config, e.g. contract data)
     - tool-name: String, the MCP tool name (e.g. \"memory_add\", \"file_write\")
     - params:    Map, the tool invocation parameters
     - context:   Map, execution context with at minimum:
                    {:agent-id   \"swarm-xxx-123\"
                     :agent-role :ling|:child-ling|:coordinator
                     :phase      :silence|:abstract|:act|nil
                     :turn       <int>
                     :budget     {:max-turns <int> :remaining <int>}}

     Returns:
       {:allowed true}
       {:allowed false :reason \"Human-readable denial reason\"}"))

;; =============================================================================
;; Hook Registry
;; =============================================================================

;; Atom holding a vector of IPreToolHook instances.
;; Order matters: hooks are checked in registration order.
(defonce ^:private hook-registry (atom []))

(defn register-hook!
  "Register a pre-tool-use hook instance.

   The hook must satisfy the IPreToolHook protocol.
   Hooks are checked in registration order during run-pre-tool-checks.

   Arguments:
   - hook: An instance satisfying IPreToolHook

   Throws: ExceptionInfo if hook does not satisfy IPreToolHook

   Returns: nil"
  [hook]
  (when-not (satisfies? IPreToolHook hook)
    (throw (ex-info "Hook must satisfy IPreToolHook protocol"
                    {:hook hook
                     :type (type hook)})))
  (swap! hook-registry conj hook)
  (log/debug "Registered pre-tool-use hook:" (type hook))
  nil)

(defn get-hooks
  "Return the current vector of registered pre-tool-use hooks.
   Returns an immutable snapshot (deref of atom)."
  []
  @hook-registry)

(defn clear-hooks!
  "Remove all registered pre-tool-use hooks.
   Useful for testing and system reset.

   Returns: nil"
  []
  (reset! hook-registry [])
  (log/debug "Cleared all pre-tool-use hooks")
  nil)

;; =============================================================================
;; Hook Execution (Short-Circuit on First Denial)
;; =============================================================================

(defn- check-single-hook
  "Run a single hook's pre-tool-check, catching exceptions.
   Returns the hook's verdict map, or a denial on exception."
  [hook tool-name params context]
  (try
    (pre-tool-check hook tool-name params context)
    (catch Exception e
      (log/warn e "Pre-tool-use hook threw exception, denying by default:"
                (type hook))
      {:allowed false
       :reason (str "Hook " (type hook) " threw: " (.getMessage e))})))

(defn run-pre-tool-checks
  "Run all registered hooks against a tool invocation.

   Short-circuits on the first denial — remaining hooks are NOT evaluated.
   If no hooks are registered, returns {:allowed true} (open by default).

   Arguments:
   - tool-name: String, the MCP tool name
   - params:    Map, tool invocation parameters
   - context:   Map, execution context (agent role, phase, budget, etc.)

   Returns:
     {:allowed true}                          — all hooks approved
     {:allowed false :reason \"...\" :hook <type>} — first denial wins

   Performance: O(n) worst case where n = number of hooks.
   Expected: O(1) for denied calls (first hook rejects)."
  [tool-name params context]
  (let [hooks @hook-registry]
    (if-let [_ (seq hooks)]
      (reduce
       (fn [_acc hook]
         (let [verdict (check-single-hook hook tool-name params context)]
           (if (contains? verdict :allowed)
             (if (:allowed verdict)
               {:allowed true}       ;; this hook approved, continue
               (reduced             ;; denied — short-circuit
                (assoc verdict :hook (type hook))))
             ;; Malformed verdict (no :allowed key) — deny defensively
             (reduced
              {:allowed false
               :reason (str "Hook " (type hook)
                            " returned malformed verdict (missing :allowed key)")
               :hook (type hook)}))))
       {:allowed true}
       hooks)
      ;; No hooks registered — open by default
      {:allowed true})))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Verdict
  "run-pre-tool-checks result: {:allowed true}, or a denial carrying the
   reason and the denying hook's type."
  [:or
   [:map {:closed true} [:allowed [:= true]]]
   [:map [:allowed [:= false]] [:reason {:optional true} :any] [:hook :any]]])

(def ^:private Hook
  [:fn {:error/message "should satisfy IPreToolHook"
        :gen/return (reify IPreToolHook
                      (pre-tool-check [_ _ _ _] {:allowed true}))}
   #(satisfies? IPreToolHook %)])

(m/=> register-hook! [:=> [:cat :any] :nil])
(m/=> get-hooks [:=> [:cat] [:vector Hook]])
(m/=> clear-hooks! [:=> [:cat] :nil])
(m/=> run-pre-tool-checks [:=> [:cat :string [:maybe :map] [:maybe :map]] Verdict])
