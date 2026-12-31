;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.backends
  "Community-detection backend registry — ISP/DIP for clustering.

   Mirrors `artisan.carto.suggest.scorers.centrality-backends`
   (IPageRankBackend): small protocol + defrecord registry +
   `resolve-backend`. Resolution is EXPLICIT-ONLY — no :auto heuristic,
   and no silent fallback: unknown/unavailable backends throw.

   NOTE on naming: `hive-knowledge.graph-algos.protocols/ICommunities`
   already exists and is SNAPSHOT-shaped. This protocol is EDGES-shaped
   (`-detect [this edges weight-fn opts]`) to match the mcp/cluster.clj
   call site — hence the distinct name `ICommunityBackend`.

   Backends:
   - :louvain           — Phase-1 Louvain; the kernel is chosen per call by
                          [:kg-lifecycle :communities :louvain-kernel]
                          (graph-algos.config): :csr (default, the
                          flat-array snapshot kernel algo.louvain-csr) or
                          :reference (the map-based algo.louvain).
   - :louvain-csr       — always the snapshot kernel.
   - :louvain-reference — always the map-based reference implementation.
   - :leiden            — Louvain + per-community refinement. Carries an
                          edge-count heap guard (see `leiden-edge-cap`).
   - :label-propagation — jgrapht LabelPropagationClustering."
  (:require [hive-knowledge.graph-algos.algo.louvain :as louvain]
            [hive-knowledge.graph-algos.algo.louvain-csr :as louvain-csr]
            [hive-knowledge.graph-algos.config :as config]
            [hive-knowledge.graph-algos.algo.leiden :as leiden]
            [hive-knowledge.graph-algos.algo.label-propagation :as label-prop]
            [hive-dsl.result :as r]
            [hive-knowledge.graph-algos.schema :as gs]
            [malli.core :as m]))

;;; ============================================================================
;;; Protocol — ISP
;;; ============================================================================

(defprotocol ICommunityBackend
  "Pluggable community-detection engine over an edge-map seq.
   Every backend honours the same contract: `-detect` returns
   Result<{:labels {node-id label} :communities int ...}> — same shape
   the algo/* detect-communities fns already emit."
  (-backend-name [this]
    "Stable keyword identifier (:louvain | :leiden | :label-propagation).")
  (-available? [this]
    "True when the backend can run in the current JVM. MUST NOT throw;
     the resolver inspects this before dispatch.")
  (-detect [this edges weight-fn opts]
    "Detect communities over `edges` (seq of {:from :to :relation
     :confidence} maps). Returns Result — r/err on guard refusal or
     compute failure, never throws for size."))

;;; ============================================================================
;;; Scale guard
;;; ============================================================================

(def ^:const leiden-edge-cap
  "Refuse :leiden above this edge count (heap/runtime guard).
   Rationale: leiden v0.1 refiltered the FULL edge seq per community
   (O(C·E)) which warranted a ~200k cap; the current port lifts that
   bottleneck, so the guard sits at 2M edges instead."
  2000000)

;;; ============================================================================
;;; Concrete backends
;;; ============================================================================

(defrecord LouvainBackend [read-config]
  ICommunityBackend
  (-backend-name [_] :louvain)
  (-available?   [_] true)
  (-detect       [_ edges weight-fn opts]
    (case (:louvain-kernel (read-config))
      :reference (louvain/detect-communities edges weight-fn opts)
      (louvain-csr/detect-communities edges weight-fn opts))))

(defrecord LouvainCsrBackend []
  ICommunityBackend
  (-backend-name [_] :louvain-csr)
  (-available?   [_] true)
  (-detect       [_ edges weight-fn opts]
    (louvain-csr/detect-communities edges weight-fn opts)))

(defrecord LouvainReferenceBackend []
  ICommunityBackend
  (-backend-name [_] :louvain-reference)
  (-available?   [_] true)
  (-detect       [_ edges weight-fn opts]
    (louvain/detect-communities edges weight-fn opts)))

(defrecord LeidenBackend []
  ICommunityBackend
  (-backend-name [_] :leiden)
  (-available?   [_] true)
  (-detect       [_ edges weight-fn opts]
    (let [n (count edges)]
      (if (> n leiden-edge-cap)
        (r/err :leiden/graph-too-large {:edges n :cap leiden-edge-cap})
        (leiden/detect-communities edges weight-fn opts)))))

(defrecord LabelPropagationBackend []
  ICommunityBackend
  (-backend-name [_] :label-propagation)
  (-available?   [_] true)
  (-detect       [_ edges weight-fn opts]
    (label-prop/detect-communities edges weight-fn opts)))

;;; ============================================================================
;;; Registry + resolver — DIP
;;; ============================================================================

(def ^:private registry
  {:louvain           (->LouvainBackend config/read-config)
   :louvain-csr       (->LouvainCsrBackend)
   :louvain-reference (->LouvainReferenceBackend)
   :leiden            (->LeidenBackend)
   :label-propagation (->LabelPropagationBackend)})

(def backend-keys
  "Registered backend keywords — for callers building :supported error data."
  (set (keys registry)))

(defn list-backends
  "Diagnostic: backend keyword → availability."
  []
  (into {} (for [[k b] registry] [k (-available? b)])))

(m/=> list-backends [:=> [:cat] [:map-of :keyword :boolean]])

(defn resolve-backend
  "Explicit-only backend lookup — mirrors centrality-backends'
   no-silent-fallback rule. Throws ex-info {:reason :unknown-backend}
   on miss; {:reason :backend-unavailable} when registered but unable
   to run in this JVM."
  [k]
  (if-let [b (get registry k)]
    (if (-available? b)
      b
      (throw (ex-info (str "Community backend " k " is not available")
                      {:reason    :backend-unavailable
                       :requested k
                       :available (->> (list-backends) (filter val) (map key) set)})))
    (throw (ex-info (str "Unknown community backend: " k)
                    {:reason     :unknown-backend
                     :requested  k
                     :registered backend-keys}))))

(defn detect-louvain
  "The :louvain backend's detect: the configured Louvain kernel over `edges`,
   in algo.louvain/detect-communities' result shape. The entry point for
   callers that ran algo.louvain directly (synth loop, emergence seeding)."
  ([edges weight-fn] (detect-louvain edges weight-fn nil))
  ([edges weight-fn opts]
   (-detect (get registry :louvain) edges weight-fn opts)))

(m/=> detect-louvain [:function
                      [:=> [:cat gs/Arcs gs/WeightFn] gs/LouvainResult]
                      [:=> [:cat gs/Arcs gs/WeightFn gs/Opts] gs/LouvainResult]])

(m/=> resolve-backend [:=> [:cat :keyword] [:fn {:error/message "should satisfy ICommunityBackend"} #(satisfies? ICommunityBackend %)]])