;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.kanban.context-for-task.ports
  "Ports (DIP) for the context-for-task pipeline.

   Each protocol abstracts one external dependency so the orchestrator
   never calls `requiring-resolve` directly. Adapters live in
   `hive-knowledge.kanban.context-for-task.adapters`.")

(defprotocol MemorySearch
  "Semantic memory search."
  (search [this keywords scope]
    "Search memory with keyword vector and scope. Returns a vector of
     hit-maps (or empty). Adapters MAY surface failures via Result; the
     domain treats nil/empty as 'no hits'."))

(defprotocol EnrichmentService
  "Multi-level (L1/L2/L3) file enrichment."
  (enrich [this paths keywords scope]
    "Run enrichment for file paths under scope, biased by keywords.
     Returns enrichment payload map or nil on graceful skip."))

(defprotocol ContextStore
  "Short-TTL context-store batch writer."
  (put-batch! [this batch]
    "Persist a batch map of {category → {:data … :tags … :ttl-ms …}}.
     Returns map of {category → ctx-id} (or {} on no-op / failure)."))

(defprotocol KgGather
  "Shared KG subgraph collector."
  (gather [this ids scope]
    "Gather a unified KG subgraph for seed ids under scope.
     Returns {:nodes #{} :edges []} on graceful failure."))

(defprotocol KgFacade
  "Read-side bridge to the FOSS knowledge-graph store.

   This is the ONLY seam through which IP code reaches the FOSS
   `hive-mcp.knowledge-graph.*` namespaces. Adapters in
   `.adapters` resolve the FOSS function lazily via
   `requiring-resolve`; alternative implementations may be injected
   at IAddon registration time so the FOSS layer never reaches into
   the IP namespace."
  (get-entry [this entry-id]
    "Fetch a raw KG entry (kanban task, memory entry, snippet, …)
     by id. Returns the entry map or nil when absent. Adapters
     MUST NOT throw on missing entries — return nil."))
