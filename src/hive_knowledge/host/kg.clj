(ns hive-knowledge.host.kg
  "The host's knowledge-graph edge store, soft-resolved.

   hive-mcp owns the KG connection and is not published to maven, so a
   load-time require of hive-mcp.knowledge-graph.* makes the requiring
   namespace unloadable wherever the host is absent. Every call here resolves
   through the var at call time (hive-addon.host).

   Degradation is split by direction. READS answer nil, which every call site
   already treats as \"no edges\": an (r/err ..) map would be WRONG, because a
   map is truthy and would be threaded on as if it were edge data. The WRITE
   returns (r/err :host/absent ..), because an edge that was not persisted must
   not read as one that was.

   This is a soft-resolution seam, not a port. The durable answer for the KG is
   a hive-contracts port that both the host and this addon implement against;
   until that exists, this namespace is the ONE place the coupling is written
   down."
  (:require [hive-addon.host :as host]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Writes: absence is an error, never a silent no-op
;; =============================================================================

;; add-edge! transacts per edge through the coalescing queue, so its edges are
;; not necessarily on disk when it returns (at the tool boundary it also pays a
;; durability barrier). add-edges-sync! transacts the whole batch through
;; conn/transact-sync!, so a caller that must COUNT durable rows uses it.
(host/defsoft add-edge! 'hive-mcp.knowledge-graph.edges/add-edge!)
(host/defsoft add-edges-sync! 'hive-mcp.knowledge-graph.edges.write/add-edges-sync!)
(host/defsoft update-edge-confidence! 'hive-mcp.knowledge-graph.edges/update-edge-confidence!)
(host/defsoft remove-edge! 'hive-mcp.knowledge-graph.edges/remove-edge!)

;; =============================================================================
;; Reads: absence is "no edges"
;; =============================================================================

(host/defsoft get-all-edges 'hive-mcp.knowledge-graph.edges/get-all-edges
  :absent (constantly nil))
(host/defsoft get-edges-from 'hive-mcp.knowledge-graph.edges/get-edges-from
  :absent (constantly nil))
(host/defsoft get-edges-to 'hive-mcp.knowledge-graph.edges/get-edges-to
  :absent (constantly nil))
(host/defsoft get-edges-by-scope 'hive-mcp.knowledge-graph.edges/get-edges-by-scope
  :absent (constantly nil))
(host/defsoft batch-get-edges-from 'hive-mcp.knowledge-graph.edges/batch-get-edges-from
  :absent (constantly nil))
(host/defsoft batch-get-edges-to 'hive-mcp.knowledge-graph.edges/batch-get-edges-to
  :absent (constantly nil))
(host/defsoft find-edge 'hive-mcp.knowledge-graph.edges/find-edge
  :absent (constantly nil))
(host/defsoft find-edges-between 'hive-mcp.knowledge-graph.edges/find-edges-between
  :absent (constantly nil))
(host/defsoft edge-stats 'hive-mcp.knowledge-graph.edges/edge-stats
  :absent (constantly nil))

(host/defsoft traverse 'hive-mcp.knowledge-graph.queries/traverse
  :absent (constantly nil))

;; =============================================================================
;; Connection: reads answer nil, the transaction is an error when absent
;; =============================================================================

(host/defsoft entid 'hive-mcp.knowledge-graph.connection/entid
  :absent (constantly nil))
(host/defsoft pull-entity 'hive-mcp.knowledge-graph.connection/pull-entity
  :absent (constantly nil))
(host/defsoft db-snapshot 'hive-mcp.knowledge-graph.connection/db-snapshot
  :absent (constantly nil))
(host/defsoft query 'hive-mcp.knowledge-graph.connection/query
  :absent (constantly nil))
(host/defsoft gen-edge-id 'hive-mcp.knowledge-graph.connection/gen-edge-id
  :absent (constantly nil))
(host/defsoft transact! 'hive-mcp.knowledge-graph.connection/transact!)

(host/defsoft transact-sync! 'hive-mcp.knowledge-graph.connection/transact-sync!)

;; =============================================================================
;; Schema: registration is a side effect on the host, so absence is an error.
;; valid-confidence? REFUSES when the host is absent: a validator that cannot
;; consult its schema must not wave values through.
;; =============================================================================

(host/defsoft register-kg-schema! 'hive-mcp.knowledge-graph.schema/register-kg-schema!)
(host/defsoft register-relation-type! 'hive-mcp.knowledge-graph.schema/register-relation-type!)
(host/defsoft register-relation-types! 'hive-mcp.knowledge-graph.schema/register-relation-types!)
(host/defsoft valid-confidence? 'hive-mcp.knowledge-graph.schema/valid-confidence?
  :absent (constantly false))

(defn available?
  "True when the host's KG edge store is on the classpath right now."
  []
  (host/available? 'hive-mcp.knowledge-graph.edges/get-all-edges))
