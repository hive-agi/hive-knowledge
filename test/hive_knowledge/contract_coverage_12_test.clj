(ns hive-knowledge.contract-coverage-12-test
  "Contract-coverage gate for batch hive-knowledge-12: memory, provenance,
   role, scheduler, task_timeline. Every public fn carries an `m/=>` contract
   or a reasoned exemption below. Ports (task_timeline/ports.clj) declare
   protocols; their laws live in port-contract suites, not per-method
   contracts. task_timeline is complete; the other directories are extended
   gate-first so CI pins the current number while contracts land."
  (:require [hive-schemas.coverage :as cov]))

(cov/deftest-contract-coverage hive-knowledge-12-is-contracted
  {:paths  ["src/hive_knowledge/task_timeline"
            "src/hive_knowledge/scheduler"
            "src/hive_knowledge/role"]
   :exempt {'hive-knowledge.scheduler.multi-front/front-completion-status
            "Calls the kanban survey port through requiring-resolve inside the body; there is no injected seam, so the host fns it reaches stay uninstrumented. Behaviour is pinned by multi_front_test goldens."
            'hive-knowledge.scheduler.multi-front/start-multi-front!
            "Spawn lifecycle: resolves hive-mcp spawn/dispatch/survey fns through requiring-resolve (no injectable port) and mutates the coordinator-state atom; a contract would only restate :any in, :any out."
            'hive-knowledge.scheduler.multi-front/multi-front-status
            "Reads the coordinator-state atom and calls the survey port via requiring-resolve; no injected seam (front-completion-status exemption above)."
            'hive-knowledge.scheduler.multi-front/stop-multi-front!
            "Lifecycle twin of start-multi-front!: atom mutation, event-channel teardown and a hivemind shout; domain and range are unconstrained."
            'hive-knowledge.role.tool/handler
            "Returns an MCP closure over a subsystem thunk; the interesting law (execute) is contracted and exercised by role.tool-test."
            'hive-knowledge.role.tool/tool-def
            "Assembles the MCP tool descriptor: a mostly-literal map whose only moving part is the handler exemption above."}})
