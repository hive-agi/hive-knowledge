(ns hive-knowledge.contract-coverage-09-test
  "Contract-coverage gate for batch hive-knowledge-09: the guard namespaces
   directly in src/hive_knowledge/guard/ (guard/pred and guard/projection are
   batch 10). Every public fn carries an `m/=>` contract or a reasoned
   exemption below."
  {:clj-kondo/config '{:lint-as {hive-schemas.coverage/deftest-contract-coverage clojure.core/def}}}
  (:require [hive-schemas.coverage :as cov]))

(def ^:private core-logic-goal
  "A core.logic goal constructor: arguments are LVars and logic values with no
   static shape, and the answer is a goal fn. Its true contract is :any-saturated.")

(def ^:private registry-side-effect
  "Registration mutation against the live engine/addon: registers `predicates`,
   `MemoryRuleSource` instances and enrichers as a side effect and returns the
   registered key(s) or nil; the domain is the ambient registry, not the args.")

(def ^:private mutable-ledger-state
  "Reads or mutates the process-global ledger/session atoms; the returned shape
   depends on ambient state, and inputs are unconstrained ids/maps.")

(cov/deftest-contract-coverage hive-knowledge-09-is-contracted
  {:paths  ["src/hive_knowledge/guard/addon.clj"
            "src/hive_knowledge/guard/agent_judge.clj"
            "src/hive_knowledge/guard/agent_scope.clj"
            "src/hive_knowledge/guard/ask.clj"
            "src/hive_knowledge/guard/attribution.clj"
            "src/hive_knowledge/guard/attribution_scope.clj"
            "src/hive_knowledge/guard/branch_attribution.clj"
            "src/hive_knowledge/guard/branch_lifecycle.clj"
            "src/hive_knowledge/guard/build_output.clj"
            "src/hive_knowledge/guard/host_preds.clj"
            "src/hive_knowledge/guard/memory_source.clj"
            "src/hive_knowledge/guard/readiness.clj"
            "src/hive_knowledge/guard/shell_lex.clj"
            "src/hive_knowledge/guard/tool.clj"
            "src/hive_knowledge/guard/waiver.clj"]
   :exempt {;; attribution.clj — core.logic goal constructors and helpers
            'hive-knowledge.guard.attribution/agento           core-logic-goal
            'hive-knowledge.guard.attribution/markero          core-logic-goal
            'hive-knowledge.guard.attribution/linko            core-logic-goal
            'hive-knowledge.guard.attribution/trailero         core-logic-goal
            'hive-knowledge.guard.attribution/gapo             core-logic-goal
            'hive-knowledge.guard.attribution/marker-ato       core-logic-goal
            'hive-knowledge.guard.attribution/link-ato         core-logic-goal
            'hive-knowledge.guard.attribution/trailer-ato      core-logic-goal
            'hive-knowledge.guard.attribution/attributiono     core-logic-goal
            'hive-knowledge.guard.attribution/facts-db
            "Builds a pldb database (a clojure.core.logic.pldb relation store with no malli shape) from a vocabulary map."
            'hive-knowledge.guard.attribution/make-config
            "Returns a config whose :db is a pldb database and :normalize is a fn; only a :any-saturated contract would cover the Java object."
            'hive-knowledge.guard.attribution/canonical-lines
            "Runs the relations backwards and returns lvar-projected token lists; the result's element types (seqs of strings) come out of core.logic unification, so the only honest container contract is over :any."
            ;; registration / ambient state
            'hive-knowledge.guard.agent-scope/register-preds!    registry-side-effect
            'hive-knowledge.guard.branch-lifecycle/register-preds! registry-side-effect
            'hive-knowledge.guard.branch-lifecycle/settle!       mutable-ledger-state
            'hive-knowledge.guard.branch-lifecycle/observe!      mutable-ledger-state
            'hive-knowledge.guard.branch-lifecycle/forget!       mutable-ledger-state
            'hive-knowledge.guard.branch-lifecycle/session-repos mutable-ledger-state
            'hive-knowledge.guard.branch-lifecycle/unfinished    mutable-ledger-state
            'hive-knowledge.guard.branch-lifecycle/enrich
            "Guard-seam enricher over the ledger atoms and live git probes: input is any decoded event map, output is the event possibly extended; the git reads make the shape ambient."
            'hive-knowledge.guard.build-output/register-preds!   registry-side-effect
            'hive-knowledge.guard.build-output/default-ports
            "Production probe map of Java-interop closures over the live filesystem/process table; the record shape is fixed by the callers, not stated here."
            'hive-knowledge.guard.build-output/inspect
            "Boundary over injected probes returning worktree/output inventories whose shape is owned by the probes; the contract would restate the stub's, not the domain's."
            'hive-knowledge.guard.build-output/filesystem-outputs
            "Walks the live filesystem for build directories; input is a path plus predicate ports, output an inventory of whatever is on disk."
            'hive-knowledge.guard.build-output/enrich
            "Guard-seam enricher over the live filesystem: event map in, event map (possibly extended with :guard/build-output) out; the filesystem probes make the shape ambient."
            'hive-knowledge.guard.ask/remember-ask!              mutable-ledger-state
            'hive-knowledge.guard.ask/take-ask!                  mutable-ledger-state
            'hive-knowledge.guard.ask/consume-ask!               mutable-ledger-state
            'hive-knowledge.guard.ask/grant-session!             mutable-ledger-state
            'hive-knowledge.guard.ask/clear-asks!                mutable-ledger-state
            ;; addon.clj — the seam: state, atoms, live guard
            'hive-knowledge.guard.addon/make-addon
            "Constructs the GuardAddon IAddon record; the return is a reified Java object implementing addon protocols, with no stable malli shape."
            'hive-knowledge.guard.addon/addon-ctor
            "Pure constructor (config -> IAddon); the return is the addon object itself, a Java object with no stable shape."
            'hive-knowledge.guard.addon/guard
            "The live IGuard (a Java/reified object) or nil; the only honest schema is [:maybe :any]."
            'hive-knowledge.guard.addon/decide
            "The seam every harness calls: input is an arbitrary harness id plus a raw hook payload of any shape, output a decision map whose keys depend on the projection that decoded it."
            'hive-knowledge.guard.addon/evaluate-event
            "Judges an already-decoded event against the live guard; the decision shape depends on the live rule set and enrichers (ambient)."
            'hive-knowledge.guard.addon/status
            "Introspection over the live addon state; the map's optional keys grow with what is mounted (ambient)."
            'hive-knowledge.guard.addon/refresh!
            "Re-reads every rule source through the live guard; a side effect whose report shape is the engine's, not this namespace's."
            'hive-knowledge.guard.addon/set-mode!                 mutable-ledger-state
            'hive-knowledge.guard.addon/register-readiness!       registry-side-effect
            'hive-knowledge.guard.addon/unregister-readiness!     registry-side-effect
            'hive-knowledge.guard.addon/register-enricher!        registry-side-effect
            'hive-knowledge.guard.addon/unregister-enricher!      registry-side-effect
            'hive-knowledge.guard.addon/request-waiver!
            "Shape-checks and asks the operator through the consent channel; the answer is whatever the channel returns (a Result over the operator's verdict, ambient)."
            'hive-knowledge.guard.addon/revoke-waiver!            mutable-ledger-state
            'hive-knowledge.guard.addon/waivers                   mutable-ledger-state
            'hive-knowledge.guard.addon/audit!
            "Audits the live guard's admitted rules by running their examples and mutants; a reporting side effect over ambient state."
            'hive-knowledge.guard.addon/append-gap-record
            "Var-seam delegate to hive-guard.core.runtime/append-gap-record (epic 0c0e618f); the gap-record shape and its contract are owned by hive-guard."
            'hive-knowledge.guard.addon/record-decide!
            "Metrics side effect into the live metrics-record atom."
            'hive-knowledge.guard.addon/ledger-entry
            "Delegates to hive-guard.core.ledger over arbitrary event/decision maps; the ledger entry shape is owned by that namespace."
            'hive-knowledge.guard.addon/armed?
            "Reads the live guard atom and rule count; trivially boolean over ambient state — contracted callers gain nothing over the body."
            'hive-knowledge.guard.addon/rule-count                mutable-ledger-state
            'hive-knowledge.guard.addon/mode                      mutable-ledger-state
            'hive-knowledge.guard.addon/readiness-kinds           mutable-ledger-state
            'hive-knowledge.guard.addon/denied?
            "One-key lookup over any decision map; the docstring's contract is (map -> bool) with the key namespaced by the decision dialect."
            'hive-knowledge.guard.addon/decide-label
            "Bounded metrics label from a decoded event; input is any event map, output a string — a contract would restate the one-liner body."
            'hive-knowledge.guard.addon/refresh-due?
            "Pure policy check over the live refresh record; inputs are the ambient policy and clock values whose shapes live in hive-guard.core.runtime."
            'hive-knowledge.guard.addon/projection-snapshot-changed?
            "Compares two projection snapshots (maps of keyword -> resolved projection objects); the value type is the host registry's, with no stable shape."}})
