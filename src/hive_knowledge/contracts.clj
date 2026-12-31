(ns hive-knowledge.contracts
  "Malli schemas for FSM-enforced agent role contracts.

   Defines the contract schema that governs what tools each agent role
   can use in each phase of execution. Contracts are the foundation of
   the FSM behavioral enforcement layer.

   Key concepts:
   - Role: Agent archetype (:coordinator, :ling, :child-ling)
   - Phase: Execution phase with tool access rules
   - Contract: Complete role definition with phases and budget
   - Immutable prohibitions: Tools that a role can NEVER use regardless of phase

   Contract shape:
     {:role     :keyword
      :phases   [{:id :keyword, :allowed-tools #{strings}, :denied-tools #{strings}}]
      :budget   {:max-turns int}
      :immutable-prohibitions #{strings}}

   See also:
   - hive-mcp.agent.permissions — Runtime permission enforcement
   - hive-mcp.agent.sdk.saa    — SAA phase definitions"
  (:require [malli.core :as m]
            [malli.error :as me]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Atomic Types
;; =============================================================================

(def ToolName
  "A tool name string (matches existing tool-categories in permissions.clj)."
  [:string {:min 1}])

(def ToolSet
  "Set of tool name strings."
  [:set ToolName])

;; =============================================================================
;; Phase Schema
;; =============================================================================

(def PhaseId
  "Phase identifier keyword."
  :keyword)

(def Phase
  "A single execution phase within a contract.

   - :id            — Unique phase identifier (e.g. :silence, :abstract, :act)
   - :allowed-tools — Set of tools permitted in this phase
   - :denied-tools  — Set of tools explicitly denied (overrides allowed)
   - :description   — Human-readable phase description"
  [:map
   [:id PhaseId]
   [:allowed-tools ToolSet]
   [:denied-tools {:optional true :default #{}} ToolSet]
   [:description {:optional true} [:maybe :string]]])

;; =============================================================================
;; Budget Schema
;; =============================================================================

(def Budget
  "Budget constraints for an agent contract.

   - :max-turns      — Maximum agentic turns before forced termination
   - :max-budget-usd — Optional USD spending cap (for model API calls)"
  [:map
   [:max-turns [:int {:min 1}]]
   [:max-budget-usd {:optional true} [:maybe [:double {:min 0.0}]]]])

;; =============================================================================
;; Contract Schema
;; =============================================================================

(def AgentRole
  "Valid agent role keywords."
  [:enum :coordinator :ling :child-ling])

(def Contract
  "Complete agent role contract.

   - :role                   — Agent archetype (:coordinator, :ling, :child-ling)
   - :phases                 — Ordered sequence of execution phases
   - :budget                 — Turn/cost budget constraints
   - :immutable-prohibitions — Tools NEVER allowed regardless of phase (overrides all)
   - :description            — Human-readable contract description"
  [:map
   [:role AgentRole]
   [:phases [:vector {:min 1} Phase]]
   [:budget Budget]
   [:immutable-prohibitions {:optional true :default #{}} ToolSet]
   [:description {:optional true} [:maybe :string]]])

;; =============================================================================
;; Predefined Tool Sets (derived from agent/permissions.clj)
;; =============================================================================

(def read-only-tools
  "Read-only observation tools."
  #{"read_file" "grep" "glob_files"
    "cider_doc" "cider_info" "cider_complete"
    "magit_status" "magit_diff" "magit_log" "magit_branches"
    "kondo_lint" "kondo_analyze" "scc"})

(def memory-kg-tools
  "Memory and Knowledge Graph tools."
  #{"memory_query" "memory_search" "memory_add"
    "kg_traverse" "kg_context" "kg_impact"})

(def write-tools
  "File mutation tools."
  #{"file_write"})

(def coordination-tools
  "Hivemind coordination tools."
  #{"hivemind_shout" "hivemind_ask" "hivemind_status"
    "kanban" "session"})

(def eval-tools
  "Code evaluation tools."
  #{"clojure_eval" "cider_eval_silent" "cider_eval"})

(def git-write-tools
  "Git mutation tools."
  #{"magit_stage" "magit_commit" "magit_push" "magit_pull" "magit_fetch"})

(def spawn-tools
  "Agent spawning tools — restricted from most roles."
  #{"spawn_agent" "spawn_ling"})

(def destructive-tools
  "Potentially destructive tools (unrestricted shell access)."
  #{"bash"})

;; =============================================================================
;; Predefined Contracts
;; =============================================================================

(def coordinator-contract
  "Contract for the coordinator (human-facing, full access).

   Single unrestricted phase, no immutable prohibitions."
  {:role :coordinator
   :phases [{:id :unrestricted
             :allowed-tools (reduce into #{}
                              [read-only-tools memory-kg-tools write-tools
                               coordination-tools eval-tools git-write-tools
                               spawn-tools destructive-tools])
             :denied-tools #{}
             :description "Full unrestricted access — human-in-the-loop oversight"}]
   :budget {:max-turns 200}
   :immutable-prohibitions #{}
   :description "Coordinator: full tool access, human-in-the-loop"})

(def ling-contract
  "Contract for ling agents following SAA phases.

   Silence: Read-only observation + coordination (shout progress)
   Abstract: Add memory + KG synthesis
   Act: Full implementation minus spawning

   Immutable: spawn-tools always denied (lings coordinate, not spawn)."
  {:role :ling
   :phases [{:id :silence
             :allowed-tools (into read-only-tools coordination-tools)
             :denied-tools (reduce into #{} [write-tools spawn-tools
                                             destructive-tools git-write-tools])
             :description "Observe quietly — read files, query memory, traverse KG"}
            {:id :abstract
             :allowed-tools (reduce into #{}
                              [read-only-tools memory-kg-tools coordination-tools])
             :denied-tools (reduce into #{} [write-tools spawn-tools
                                             destructive-tools git-write-tools])
             :description "Synthesize observations into a plan — memory + KG access"}
            {:id :act
             :allowed-tools (reduce into #{}
                              [read-only-tools memory-kg-tools write-tools
                               coordination-tools eval-tools git-write-tools
                               destructive-tools])
             :denied-tools spawn-tools
             :description "Execute the plan with full tool access minus spawn"}]
   :budget {:max-turns 50}
   :immutable-prohibitions spawn-tools
   :description "Ling: SAA-phased execution, no spawning capability"})

(def child-ling-contract
  "Contract for child-lings (sublings).

   Subset of parent ling's tools — can never exceed parent's phase access.
   No spawn, no destructive, no git-write."
  {:role :child-ling
   :phases [{:id :silence
             :allowed-tools read-only-tools
             :denied-tools (reduce into #{} [write-tools spawn-tools
                                             destructive-tools git-write-tools
                                             coordination-tools])
             :description "Observe — read-only, no coordination"}
            {:id :abstract
             :allowed-tools (into read-only-tools memory-kg-tools)
             :denied-tools (reduce into #{} [write-tools spawn-tools
                                             destructive-tools git-write-tools])
             :description "Synthesize — memory + KG, no writes"}
            {:id :act
             :allowed-tools (reduce into #{}
                              [read-only-tools memory-kg-tools write-tools eval-tools])
             :denied-tools (reduce into #{} [spawn-tools destructive-tools git-write-tools])
             :description "Act — write files + eval, no spawn/bash/git-push"}]
   :budget {:max-turns 30}
   :immutable-prohibitions (into spawn-tools destructive-tools)
   :description "Child-ling: subset of parent, no spawn, no destructive"})

;; =============================================================================
;; Contract Registry
;; =============================================================================

(def contracts
  "Registry of predefined contracts by role."
  {:coordinator coordinator-contract
   :ling        ling-contract
   :child-ling  child-ling-contract})

;; =============================================================================
;; Validators
;; =============================================================================

(defn validate-contract
  "Validate a contract map against the Malli schema.

   Returns {:valid? true/false, :errors nil | humanized-errors}"
  [contract]
  (if (m/validate Contract contract)
    {:valid? true :errors nil}
    {:valid? false
     :errors (me/humanize (m/explain Contract contract))}))

(defn valid-contract?
  "Predicate: is the contract map valid?"
  [contract]
  (m/validate Contract contract))

(defn explain-contract
  "Explain validation errors for a contract."
  [contract]
  (m/explain Contract contract))

;; =============================================================================
;; Phase Queries
;; =============================================================================

(defn get-phase
  "Look up a phase by ID within a contract.

   Returns the phase map or nil."
  [contract phase-id]
  (some #(when (= phase-id (:id %)) %) (:phases contract)))

(defn tool-allowed?
  "Check if a tool is allowed in a specific phase of a contract.

   A tool is allowed if:
   1. It is in the phase's :allowed-tools AND
   2. It is NOT in the phase's :denied-tools AND
   3. It is NOT in the contract's :immutable-prohibitions

   Returns truthy (the tool name) or nil."
  [contract phase-id tool-name]
  (when-let [phase (get-phase contract phase-id)]
    (and (contains? (:allowed-tools phase) tool-name)
         (not (contains? (or (:denied-tools phase) #{}) tool-name))
         (not (contains? (or (:immutable-prohibitions contract) #{}) tool-name))
         tool-name)))

(defn denied-reason
  "Return reason string if tool is denied, nil if allowed.

   Checks in priority order:
   1. Phase not found
   2. Immutable prohibition
   3. Phase denied-tools
   4. Not in allowed-tools"
  [contract phase-id tool-name]
  (let [phase (get-phase contract phase-id)]
    (cond
      (nil? phase)
      (str "Phase :" (name phase-id)
           " not found in contract for role :" (name (:role contract)))

      (contains? (or (:immutable-prohibitions contract) #{}) tool-name)
      (str "Tool '" tool-name
           "' is in immutable prohibitions for role :" (name (:role contract)))

      (contains? (or (:denied-tools phase) #{}) tool-name)
      (str "Tool '" tool-name
           "' is explicitly denied in phase :" (name phase-id))

      (not (contains? (:allowed-tools phase) tool-name))
      (str "Tool '" tool-name
           "' is not in allowed-tools for phase :" (name phase-id))

      :else nil)))

(defn phase-ids
  "Return ordered sequence of phase IDs for a contract."
  [contract]
  (mapv :id (:phases contract)))

(defn contract-for-role
  "Look up the predefined contract for a role keyword."
  [role]
  (get contracts role))

;; =============================================================================
;; Function Contracts
;; =============================================================================

(def ^:private GenContract
  "Contract-local generator twin of Contract: the same shape with tool sets and
   phase vectors size-bounded so sampling stays small. Used only as a
   :gen/schema (and by the tests as an input generator); the public Contract
   and ToolSet schemas are unchanged."
  (let [tools [:set {:gen/max 6} ToolName]]
    [:map
     [:role AgentRole]
     [:phases [:vector {:min 1 :gen/max 4}
               [:map
                [:id PhaseId]
                [:allowed-tools tools]
                [:denied-tools {:optional true :default #{}} tools]
                [:description {:optional true} [:maybe :string]]]]]
     [:budget Budget]
     [:immutable-prohibitions {:optional true :default #{}} tools]
     [:description {:optional true} [:maybe :string]]]))

(def ^:private AnyValue
  "Anything a validator may be handed; generates real and broken contracts."
  [:any {:gen/schema [:or GenContract [:map [:role :keyword]] :string :nil]}])

(def ValidationResult
  "validate-contract's verdict: valid with nil errors, or invalid with the
   humanized errors (a map for map input, a vector of messages otherwise)."
  [:or
   [:map [:valid? [:= true]] [:errors :nil]]
   [:map [:valid? [:= false]] [:errors [:or [:map-of :keyword :any] [:vector :any]]]]])

(m/=> validate-contract [:=> [:cat AnyValue] ValidationResult])
(m/=> valid-contract? [:=> [:cat AnyValue] :boolean])
(m/=> explain-contract [:=> [:cat AnyValue] [:maybe [:map [:errors :any]]]])
(m/=> get-phase [:=> [:cat [:maybe [:map [:phases {:optional true} [:sequential :map]]]] :any]
                 [:maybe :map]])
(m/=> tool-allowed? [:=> [:cat [:maybe [:map [:phases {:optional true} [:sequential :map]]]] :any :string]
                     [:maybe [:or [:= false] :string]]])
(m/=> denied-reason [:=> [:cat [:map [:role :keyword] [:phases [:sequential :map]]] :keyword :string]
                     [:maybe :string]])
(m/=> phase-ids [:=> [:cat [:map [:phases [:sequential [:map [:id PhaseId]]]]]] [:vector PhaseId]])
(m/=> contract-for-role [:=> [:cat :any] [:maybe Contract]])

;; =============================================================================
;; Schema Registry
;; =============================================================================

(def registry
  "Schema registry entries for contract types.

   Can be merged into a global Malli registry for cross-namespace validation."
  {:contract/role       AgentRole
   :contract/phase-id   PhaseId
   :contract/phase      Phase
   :contract/budget     Budget
   :contract/tool-name  ToolName
   :contract/tool-set   ToolSet
   :contract/contract   Contract})

;; =============================================================================
;; REPL / Examples
;; =============================================================================

(comment
  ;; === Schema Validation ===

  (valid-contract? coordinator-contract)
  ;; => true

  (valid-contract? ling-contract)
  ;; => true

  (valid-contract? child-ling-contract)
  ;; => true

  (validate-contract {:role :invalid :phases [] :budget {:max-turns 0}})
  ;; => {:valid? false, :errors ...}

  ;; === Phase Queries ===

  (tool-allowed? ling-contract :silence "read_file")
  ;; => "read_file" (truthy)

  (tool-allowed? ling-contract :silence "file_write")
  ;; => nil (denied in silence phase)

  (tool-allowed? ling-contract :act "spawn_agent")
  ;; => nil (immutable prohibition)

  (tool-allowed? child-ling-contract :act "bash")
  ;; => nil (immutable prohibition)

  ;; === Denied Reasons ===

  (denied-reason ling-contract :silence "file_write")
  ;; => "Tool 'file_write' is explicitly denied in phase :silence"

  (denied-reason child-ling-contract :act "spawn_agent")
  ;; => "Tool 'spawn_agent' is in immutable prohibitions for role :child-ling"

  (denied-reason ling-contract :nonexistent "read_file")
  ;; => "Phase :nonexistent not found in contract for role :ling"

  ;; === Phase Navigation ===

  (phase-ids ling-contract)
  ;; => [:silence :abstract :act]

  (contract-for-role :ling)
  ;; => ling-contract

  ;; === All predefined contracts valid? ===
  (every? valid-contract? (vals contracts))
  ;; => true
  )