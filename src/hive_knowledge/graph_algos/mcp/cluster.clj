;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.mcp.cluster
  "MCP `kg cluster` handlers — community membership and listing.

   `kg cluster :id <id>`        → community of node + members
   `kg cluster list`             → all communities with sizes (sorted desc)
   `kg cluster recompute :algo`  → re-run detection with chosen backend
                                   (:louvain | :leiden | :label-propagation)
                                   via graph-algos.backends/resolve-backend.

   `:algo` may arrive as a keyword (coerced upstream at the digest-tools
   boundary) — handled natively here.

   The atom store `loop-communities/community-store` is shared across
   algorithms — last writer wins. For A/B comparison, call recompute
   with each algo and snapshot the store between calls."
  (:require [hive-knowledge.graph-algos.synth.loop-communities :as comm]
            [hive-knowledge.graph-algos.backends :as backends]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-knowledge.graph-algos.protocols :as p]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-knowledge.graph-algos.schema :as gs]))

(def algorithms
  "Supported community-detection backends (delegates to backends registry)."
  backends/backend-keys)

(defn- normalize-edge
  "Adapt a raw :kg-edge/* entity to the {:from :to :relation :confidence}
   shape the louvain/leiden backends consume. The default KG reader returns
   raw :kg-edge/* maps, which the backends would otherwise silently ignore."
  [e]
  {:from       (:kg-edge/from e)
   :to         (:kg-edge/to e)
   :relation   (:kg-edge/relation e)
   :confidence (or (:kg-edge/confidence e) 1.0)})

(defn- scoped-edges
  "Fetch + normalize edges for a single scope via the KG facade.
   requiring-resolve keeps graph-algos compile-decoupled from hive-mcp."
  [scope]
  (when-let [f (try (requiring-resolve 'hive-mcp.knowledge-graph.edges/get-edges-by-scope)
                    (catch Exception _ nil))]
    (mapv normalize-edge (f scope))))

(defn handle-cluster
  [{:keys [id list? recompute? algo scope]}]
  (cond
    recompute?
    (let [algo (or algo :louvain)]
      (if-not (contains? algorithms algo)
        (r/err :unknown-algorithm {:algo algo :supported algorithms})
        (let [weights (adapters/make-default-weights)
              edges   (if scope
                        (scoped-edges scope)
                        (p/-edges (adapters/make-default-reader) nil))
              backend (backends/resolve-backend algo)
              result  (backends/-detect backend edges
                                        (partial p/-weight weights) nil)]
          (if (r/err? result)
            result
            (do (reset! comm/community-store (:labels (:ok result)))
                (r/ok (cond-> (assoc (:ok result) :algo algo)
                        scope (assoc :scope scope))))))))

    list?
    (r/ok {:communities (comm/list-communities)})

    (nil? id)
    (r/err :missing-id)

    :else
    (if-let [c (comm/lookup id)]
      (r/ok {:id id :community c :members (comm/members c)})
      (r/err :no-community-assigned {:id id}))))

(m/=> handle-cluster [:=> [:cat [:map]] gs/McpResult])