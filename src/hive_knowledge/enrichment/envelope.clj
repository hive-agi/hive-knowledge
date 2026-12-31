;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.enrichment.envelope
  "IO Sandwich orchestrator — single entry point for the enrichment pipeline.

   Composes collectors → promoters → pipeline in the IO sandwich pattern:
     ACTION:      collect-structural, collect-references, collect-semantic (parallel)
     ACTION:      promote-to-l2 (needs KG edges), promote-to-l3 (needs memory)
     CALCULATION: pipeline/run-pipeline (pure)
     ACTION:      store ctx-refs in session context store

   Railway composition: any collector failure is gracefully degraded
   (empty data), pipeline proceeds with whatever data is available."
  (:require [hive-knowledge.enrichment.data :as data]
            [hive-knowledge.enrichment.collectors.structural :as coll-structural]
            [hive-knowledge.enrichment.collectors.references :as coll-references]
            [hive-knowledge.enrichment.collectors.semantic :as coll-semantic]
            [hive-knowledge.enrichment.promoters.graph :as prom-graph]
            [hive-knowledge.enrichment.promoters.context :as prom-context]
            [hive-knowledge.enrichment.pipeline :as pipeline]
            [hive-cppb.core :as cppb]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [taoensso.timbre :as log]
            [hive-knowledge.graph.edge-reader :as er]
            [hive-knowledge.host.degrade :as degrade]))

;; =============================================================================
;; Requiring-Resolve Helpers
;; =============================================================================

(defn- resolve-api!
  "Resolve a symbol via requiring-resolve. Returns Result."
  [sym]
  (if-let [v (r/guard Exception nil (requiring-resolve sym))]
    (r/ok v)
    (r/err :ns/dependency-unavailable {:symbol sym})))

;; =============================================================================
;; KG Edge Fetching (IO)
;; =============================================================================

(defn- fetch-kg-edges
  "Edges within bounded hops of `seed-ids` (the semantic seeds), optionally
   kept to `scope`. Never a whole-graph read. Returns edge collection or
   empty vector."
  [seed-ids scope]
  (let [result (r/try-effect* :enrich/kg-fetch-failed
                              (er/neighborhood-edges seed-ids {:scope scope}))]
    (if (r/ok? result)
      (:ok result)
      (do (log/debug "KG edges not available:" (:error result))
          []))))

;; =============================================================================
;; Context Store (IO)
;; =============================================================================

(defn- store-in-context!
  "Store enriched data in session context store for ctx_refs.
   Returns ctx-id or nil."
  [data tags]
  (let [result (r/let-ok [ctx-put (resolve-api! 'hive-mcp.channel.context-store/context-put!)]
                         (r/try-effect* :enrich/context-store-failed
                                        (ctx-put data :tags (set tags) :ttl-ms 300000)))]
    (if (and (r/ok? result) (string? (:ok result)))
      (:ok result)
      (do (degrade/record! :enrich/context-store {:error (:error result)}) nil))))

;; =============================================================================
;; Similarity Function Resolution (IO)
;; =============================================================================

(defn- resolve-similarity-fn
  "Resolve the structural similarity function if available."
  []
  (:ok (resolve-api! 'hive-knowledge.graph.similarity/find-structurally-similar)))

;; =============================================================================
;; CPPB Boundary (M3) — Result → response
;; =============================================================================

(cppb/defboundary enrich-result->response
  [_result]
  :doc "CPPB boundary: dispatches the wrapped enrichment Result to a response.
   On :ok returns the EnrichedContext map; on :err logs and returns
   {:error msg} (preserving the legacy callers' shape in tools.clj and
   kanban/context_for_task.clj)."
  :on-success value
  :on-failure (do (log/error "enrichment pipeline failed:" (:message error))
                  {:error (:message error)}))

;; =============================================================================
;; Public API
;; =============================================================================

(defn enrich!
  "Run the full enrichment pipeline for a seed.

   IO Sandwich:
   1. ACTION: Collect structural facts, references, semantic seeds
   2. ACTION: Fetch KG edges, run promotions (L1→L2, L2→L3)
   3. CALCULATION: Pure pipeline composition
   4. ACTION: Store ctx-refs in session context store

   Input:  Seed map (from data/make-seed)
   Output: EnrichedContext map, or {:error msg} on total failure"
  [seed]
  {:pre [(data/seed? seed)]}
  (let [wrapped
        (r/try-effect* :enrich/pipeline-failed
                       (let [t0 (System/currentTimeMillis)

                ;; === ACTION LAYER 1: Collect ===
                ;; These could run in parallel via futures if needed
                             l1-structural (r/guard Exception (data/make-l1-facts {})
                                                    (coll-structural/collect-structural seed))

                             call-sites    (r/guard Exception []
                                                    (coll-references/collect-references seed l1-structural))

                ;; Merge call-sites into L1
                             l1 (update l1-structural :call-sites into call-sites)

                             semantic-data (r/guard Exception {:code-matches [] :memory-seeds [] :seed-scores {}}
                                                    (coll-semantic/collect-semantic seed))

                ;; === ACTION LAYER 2: Promote ===
                             kg-edges      (fetch-kg-edges (keys (:seed-scores semantic-data)) (:scope seed))
                             similarity-fn (resolve-similarity-fn)

                             l2 (r/guard Exception (data/make-l2-relations {})
                                         (prom-graph/promote-to-l2
                                          l1 kg-edges
                                          (:seed-scores semantic-data)
                                          {:similarity-fn similarity-fn}))

                             l3 (r/guard Exception (data/make-l3-context {})
                                         (prom-context/promote-to-l3 seed l1 l2))

                ;; === CALCULATION LAYER: Pipeline ===
                             enriched (pipeline/run-pipeline seed l1 l2 l3)

                ;; === ACTION LAYER 3: Store context ===
                             ctx-id (store-in-context!
                                     {:summary     (:summary enriched)
                                      :kg-node-ids (:kg-node-ids enriched)
                                      :l1-stats    {:file-count (:file-count l1)
                                                    :form-count (count (:forms l1))
                                                    :ns-count   (count (:ns-graph l1))}
                                      :l2-stats    {:activated (count (:subgraph l2))
                                                    :clusters  (count (:clusters l2))}
                                      :l3-stats    {:axioms      (count (:axioms l3))
                                                    :decisions   (count (:decisions l3))
                                                    :conventions (count (:conventions l3))}}
                                     ["enrichment" (str (:depth seed))])

                ;; Update ctx-refs if stored
                             final (if ctx-id
                                     (assoc enriched :ctx-refs {"enrichment" ctx-id})
                                     enriched)

                             elapsed (- (System/currentTimeMillis) t0)]

                         (log/info "enrichment pipeline complete in" elapsed "ms:"
                                   {:files     (:file-count l1)
                                    :forms     (count (:forms l1))
                                    :activated (count (:subgraph l2))
                                    :l3-total  (+ (count (:axioms l3))
                                                  (count (:decisions l3))
                                                  (count (:conventions l3)))
                                    :nodes     (count (:kg-node-ids final))})
                         final))]
    (enrich-result->response wrapped)))

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(def EnrichFailure
  "What enrich! answers when the whole pipeline failed (CPPB boundary)."
  [:map [:error [:maybe :string]]])

(m/=> enrich! [:=> [:cat data/Seed] [:or data/EnrichedContext EnrichFailure]])
