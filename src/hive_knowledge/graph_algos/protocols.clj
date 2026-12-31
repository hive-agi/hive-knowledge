;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.protocols
  "Narrow ISP protocols for the graph-algos epic (M1 scaffold).

   Each protocol owns one concern. Sync algorithms compose IKgReader +
   IEdgeWeights + (algo). Async loops add ISynthLoop + ILoopScheduler +
   IKgWriter. Hydration is a separate IO concern.

   All algos consume snapshots (immutable) — invalidation flows from
   ISnapshotProvider on kg-edge-write events. Result/ADT via hive-dsl
   crosses every protocol boundary.")

;; =============================================================================
;; KG access (read / write / snapshot)
;; =============================================================================

(defprotocol IKgReader
  "Read access over a KG snapshot. Pure read surface."
  (-nodes      [this snapshot]              "Seq of node ids in snapshot.")
  (-edges      [this snapshot]              "Seq of edges {:from :to :relation :confidence}.")
  (-node-ids-by-tag [this snapshot tag]     "Node ids carrying tag.")
  (-neighbors  [this snapshot id direction] "Edges incident to id; direction = :in|:out|:both."))

(defprotocol IKgWriter
  "Write derived state back to KG (community labels, summaries)."
  (-write-attr  [this id attr value]   "Persist a single attr on a node.")
  (-batch-write [this updates]         "Vec of {:id :attr :value}; transactional.")
  (-delete-attr [this id attr]         "Remove derived attr."))

(defprotocol ISnapshotProvider
  "Snapshot pinning + invalidation."
  (-current-snapshot [this]                 "Opaque snapshot handle.")
  (-on-edge-write    [this listener-fn]     "Register kg-edge-write listener.")
  (-invalidate       [this snapshot-id]     "Drop caches keyed on snapshot."))

(defprotocol IGraphProjection
  "Materialise a snapshot + edge-weights into a backend-native graph object.

   Sibling protocol to IKgReader: IKgReader returns Clojure data; IGraphProjection
   returns an opaque graph (e.g. org.jgrapht.Graph). One-shot, no caching —
   caller discards after the algo runs to avoid mutability hazards (jgrapht's
   DirectedWeightedMultigraph is not thread-safe)."
  (-project [this snapshot edge-weights]
    "Returns a Java/Clojure graph object suitable for the chosen algo backend.
     Implementations free to project as directed/undirected/weighted as makes
     sense for their target library. Cuts (per IEdgeWeights/-cut?) are dropped."))

;; =============================================================================
;; Edge weights (configurable, shared by all algos)
;; =============================================================================

(defprotocol IEdgeWeights
  "Edge-type weighting strategy. Cuts modeled as 0.0."
  (-weight [this relation]              "Weight in [0.0, 1.0] for relation kw.")
  (-cut?   [this relation]              "True if this edge type is never traversed."))

;; =============================================================================
;; Sync algorithms (M2/M3/M4)
;; =============================================================================

(defprotocol IPpr
  "Personalized PageRank — sync."
  (-ppr [this snapshot seeds opts]
    "Returns Result<{node-id score}>; seeds = {id mass}; opts = {:alpha :max-iter :tol}."))

(defprotocol IRwr
  "Random Walk with Restart from a single seed — sync (M4)."
  (-rwr [this snapshot seed-id opts]
    "Returns Result<{node-id score}>; opts = {:alpha :max-iter}."))

(defprotocol IShortestPath
  "Edge-weighted shortest path + k-shortest (M3)."
  (-shortest [this snapshot from to]
    "Result<[node-id rel target-id ...]> or err :no-path.")
  (-k-shortest [this snapshot from to k]
    "Result<[path ...]> with up to k disjoint paths."))

;; =============================================================================
;; Async synth loops (M5-M9)
;; =============================================================================

(defprotocol ICommunities
  "Community detection (Louvain, M5)."
  (-detect-communities [this snapshot opts]
    "Result<{node-id community-label}>."))

(defprotocol ISynthLoop
  "Async synthesis loop. Re-callable sync via -run."
  (-loop-name [this]                   "Stable identifier kw.")
  (-run       [this snapshot opts]     "Synchronous run, returns Result<summary>."))

(defprotocol ILoopScheduler
  "Schedule + dispatch ISynthLoop instances."
  (-schedule  [this loop cron-expr]    "Register loop with cadence.")
  (-trigger   [this loop-name opts]    "Manual trigger; returns Result.")
  (-status    [this loop-name]         "Last run summary + next-fire time."))

;; =============================================================================
;; Ranking + hydration (M2 fusion + content preview)
;; =============================================================================

(defprotocol IRanker
  "Fuse PPR/RWR scores with helpfulness, recency, tag overlap."
  (-rank [this scored-nodes context]
    "scored-nodes = {id score}; context carries query tags + clock.
     Returns Result<[{:id :score :explain}] sorted desc>."))

(defprotocol IHydrator
  "Fetch node content. Mode = :none|:preview|:full."
  (-hydrate [this ids mode]
    "Result<[{:id :content :type :tags :scope}]>; preview = first 2 lines."))
