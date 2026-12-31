;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.adapters.default
  "Default protocol implementations.

   - DatahikeKgReader: reads edges/nodes via hive-mcp KG facade
   - DefaultEdgeWeights: edge weights matching M2 spec
       refines=1.0  depends-on=0.8  implements=0.7  applies-to=0.5
       co-accessed=0.2  derived-from=0.5  contradicts/supersedes=cut
   - JgraphtProjection: materialises snapshot into jgrapht DirectedWeightedMultigraph
   - DatahikeKgWriter: persists :synth/* derived attrs via hive-mcp.knowledge-graph.synth
     (destructive-guarded to :synth/* namespace only — axiom 20260429130205)

   Adapters use requiring-resolve to keep hive-knowledge compile-decoupled
  from hive-mcp."
  (:require [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.host.kg :as host-kg]
            [taoensso.timbre :as log]
            [clojure.set :as set]
            [hive-dsl.result :refer [rescue]]
            [hive-knowledge.graph.edge-reader :as er]
            [malli.core :as m]
            [hive-knowledge.graph-algos.schema :as gs])
  (:import [org.jgrapht Graph]
           [org.jgrapht.graph DefaultWeightedEdge DirectedWeightedMultigraph
                              SimpleDirectedWeightedGraph]))

(def ^:const default-edge-weights
  {:refines      1.0
   :depends-on   0.8
   :implements   0.7
   :applies-to   0.5
   :derived-from 0.5
   :co-accessed  0.2})

(def ^:const default-cuts
  #{:supersedes :contradicts})

(defrecord DefaultEdgeWeights [weights cuts]
  p/IEdgeWeights
  (-weight [_ relation]
    (if (contains? cuts relation)
      0.0
      (get weights relation 0.3)))
  (-cut?   [_ relation]
    (contains? cuts relation)))

(defn make-default-weights
  ([] (->DefaultEdgeWeights default-edge-weights default-cuts))
  ([overrides]
   (->DefaultEdgeWeights (merge default-edge-weights (:weights overrides {}))
                         (set/union default-cuts (:cuts overrides #{})))))

(m/=> make-default-weights [:function
                            [:=> [:cat] [:fn {:error/message "should satisfy IEdgeWeights"} #(satisfies? p/IEdgeWeights %)]]
                            [:=> [:cat [:map]] [:fn {:error/message "should satisfy IEdgeWeights"} #(satisfies? p/IEdgeWeights %)]]])

(defn- safe-resolve
  [sym]
  (try (requiring-resolve sym)
       (catch Exception e
         (log/debug "resolve failed:" sym (.getMessage e))
         nil)))

(defn- edge->arc
  "Project a full :kg-edge/* entity map onto the arc the algos consume."
  [e]
  {:from       (:kg-edge/from e)
   :to         (:kg-edge/to e)
   :relation   (:kg-edge/relation e)
   :confidence (or (:kg-edge/confidence e) 1.0)})

(defn- read-arcs
  "Every KG edge as {:from :to :relation :confidence}.

   Prefers the host's arc reader; falls back to projecting full edge maps
   on a host that does not publish one. Absent host reads as no edges."
  [snapshot read-all read-scoped]
  (if-let [scope (:scope snapshot)]
    (mapv edge->arc (read-scoped scope))
    (read-all)))

(defrecord DatahikeKgReader [read-all read-scoped strict?]
  p/IKgReader
  (-nodes [_ snapshot]
    ;; A scoped snapshot asks only for that scope's node ids.
    (if-let [f (safe-resolve 'hive-mcp.knowledge-graph.edges/get-all-node-ids)]
      (rescue []
        (if-let [scope (:scope snapshot)] (f scope) (f)))
      []))
  (-edges [_ snapshot]
    (if strict?
      (read-arcs snapshot read-all read-scoped)
      (rescue []
        (read-arcs snapshot read-all read-scoped))))
  (-node-ids-by-tag [_ _snapshot tag]
    (if-let [f (safe-resolve 'hive-mcp.knowledge-graph.edges/node-ids-by-tag)]
      (rescue []
        (f tag))
      []))
  (-neighbors [_ _snapshot id direction]
    (if-let [f (safe-resolve 'hive-mcp.knowledge-graph.edges/neighbors)]
      (rescue []
        (f id direction))
      [])))

(defn make-default-reader
  "The host-backed KG reader. `-edges` answers [] on a read failure unless
   opts carries `:strict? true`, in which case the failure propagates.

   An unscoped read uses the host's arc query (one Datalog join, no entity
   pulls); a host without it falls back to a BOUNDED edge read
   (`er/default-unscoped-limit`), never the full entity walk. Scoped reads
   go through the scope index."
  ([] (make-default-reader {}))
  ([{:keys [strict?]}]
   (->DatahikeKgReader
    (fn []
      (if-let [arcs (safe-resolve 'hive-mcp.knowledge-graph.edges/get-all-edge-arcs)]
        (arcs)
        (mapv edge->arc (er/scoped-or-capped nil))))
    (fn [scope] (er/read-edges {:scope scope}))
    (boolean strict?))))

(m/=> make-default-reader [:function
                           [:=> [:cat] [:fn {:error/message "should satisfy IKgReader"} #(satisfies? p/IKgReader %)]]
                           [:=> [:cat [:map]] [:fn {:error/message "should satisfy IKgReader"} #(satisfies? p/IKgReader %)]]])

;; =============================================================================
;; JgraphtProjection — Datahike edges → org.jgrapht.Graph (one-shot, no cache)
;; =============================================================================
;;
;; DirectedWeightedMultigraph is non-thread-safe. Caller MUST discard the
;; returned graph after the algo runs; never share across loops. ISynthLoop
;; scheduler already serialises per loop-name, so per-run construction is safe.

(defrecord JgraphtProjection [reader]
  p/IGraphProjection
  (-project [_ snapshot edge-weights]
    (let [g (DirectedWeightedMultigraph. DefaultWeightedEdge)]
      (doseq [n (p/-nodes reader snapshot)]
        (.addVertex g n))
      (doseq [{:keys [from to relation]} (p/-edges reader snapshot)
              :when (and from to (not (p/-cut? edge-weights relation)))
              :let  [w (p/-weight edge-weights relation)]
              :when (pos? w)]
        (.addVertex g from)
        (.addVertex g to)
        (when-let [edge (.addEdge g from to)]
          (.setEdgeWeight g edge (double w))))
      g)))

(defn make-jgrapht-projection
  "Build an IGraphProjection backed by `reader`. Each (-project ...) call
   constructs a fresh jgrapht graph — never reuse the result across threads."
  [reader]
  (->JgraphtProjection reader))

(m/=> make-jgrapht-projection [:=> [:cat [:fn {:error/message "should satisfy IKgReader"} #(satisfies? p/IKgReader %)]]
                                [:fn {:error/message "should satisfy IGraphProjection"} #(satisfies? p/IGraphProjection %)]])

(def ^:const default-graph-shape :multi)

(defn- weighted-arcs
  "[from to weight] triples. Self-loops and non-positive weights are dropped."
  [edges weight-fn]
  (into []
        (keep (fn [{:keys [from to relation confidence] :or {confidence 1.0}}]
                (when (and from to (not= from to))
                  (let [w (* (or (weight-fn relation) 0.0) (double confidence))]
                    (when (pos? w) [from to w])))))
        edges))

(defn- sum-parallel
  "{[from to] summed-weight} over arc triples."
  [triples]
  (persistent!
   (reduce (fn [m [f t w]]
             (let [k [f t]]
               (assoc! m k (+ (double (get m k 0.0)) (double w)))))
           (transient {})
           triples)))

(defn- add-arc!
  [^Graph g from to w]
  (.addVertex g from)
  (.addVertex g to)
  (when-let [e (.addEdge g from to)]
    (.setEdgeWeight g e (double w))))

(defn- build-multi
  [triples]
  (let [g (DirectedWeightedMultigraph. DefaultWeightedEdge)]
    (doseq [[f t w] triples] (add-arc! g f t w))
    g))

(defn- build-simple
  [triples]
  (let [g (SimpleDirectedWeightedGraph. DefaultWeightedEdge)]
    (doseq [[[f t] w] (sum-parallel triples)] (add-arc! g f t w))
    g))

(def ^:private graph-builders
  {:multi  build-multi
   :simple build-simple})

(defn edges->jgrapht
  "Build a fresh weighted jgrapht graph from raw edge seq + weight-fn.
   Standalone (no reader/projection). For algo files that consume edges
   directly (matching louvain's edges+weight-fn contract).

   Self-loops are dropped in every shape: no jgrapht scoring algorithm in
   use accepts them.

   `shape` selects the structure the consuming algorithm requires:
     :multi  — parallel arcs kept as separate edges (default)
     :simple — parallel arcs collapsed into one, weights SUMMED

   Throws ex-info on an unknown shape.

   Caller MUST discard the returned graph after use — non-thread-safe."
  (^Graph [edges weight-fn]
   (edges->jgrapht edges weight-fn default-graph-shape))
  (^Graph [edges weight-fn shape]
   (let [build (or (get graph-builders shape)
                   (throw (ex-info "unknown jgrapht graph shape"
                                   {:shape shape
                                    :known (set (keys graph-builders))})))]
     (build (weighted-arcs edges weight-fn)))))

(m/=> edges->jgrapht [:function
                      [:=> [:cat gs/Arcs gs/WeightFn] [:fn {:error/message "should be a jgrapht Graph"} #(instance? org.jgrapht.Graph %)]]
                      [:=> [:cat gs/Arcs gs/WeightFn [:enum :multi :simple]] [:fn {:error/message "should be a jgrapht Graph"} #(instance? org.jgrapht.Graph %)]]])

;; =============================================================================
;; DatahikeKgWriter — persists :synth/* derived attrs via hive-mcp facade
;; =============================================================================
;;
;; Destructive-guard: writes restricted to
;; :synth/* attrs. The writer refuses any keyword whose namespace ≠ "synth"
;; and logs the attempt. This prevents synth loops from accidentally clobbering
;; :kg-edge/*, :knowledge/*, or :disc/* attrs.
;;
;; Transact path is via requiring-resolve to hive-mcp.knowledge-graph.synth
;; functions (compile-decoupled, same pattern as DatahikeKgReader). If those
;; functions are not yet present, writes degrade gracefully to no-op +
;; debug-log — matching the reader's `if-let` guard.

(def ^:private ^:const synth-attr-namespace "synth")

(defn- synth-attr?
  "True iff attr is a keyword in the :synth/* namespace."
  [attr]
  (and (keyword? attr)
       (= synth-attr-namespace (namespace attr))))

(defrecord DatahikeKgWriter []
  p/IKgWriter
  (-write-attr [_ id attr value]
    (if-not (synth-attr? attr)
      (do (log/warn "DatahikeKgWriter: refusing non-:synth/* attr write"
                    {:id id :attr attr})
          nil)
      (if-let [f (safe-resolve 'hive-mcp.knowledge-graph.synth/write-attr!)]
        (rescue nil (f id attr value))
        (do (log/debug "synth writer fn not resolvable; no-op"
                       {:id id :attr attr})
            nil))))
  (-batch-write [_ updates]
    (let [safe     (filterv (comp synth-attr? :attr) updates)
          rejected (- (count updates) (count safe))]
      (when (pos? rejected)
        (log/warn "DatahikeKgWriter: rejected non-:synth/* batch entries"
                  {:rejected rejected :total (count updates)}))
      (if-let [f (safe-resolve 'hive-mcp.knowledge-graph.synth/batch-write!)]
        (rescue nil (f safe))
        (do (log/debug "synth batch-writer fn not resolvable; no-op"
                       {:count (count safe)})
            nil))))
  (-delete-attr [_ id attr]
    (if-not (synth-attr? attr)
      (do (log/warn "DatahikeKgWriter: refusing non-:synth/* attr delete"
                    {:id id :attr attr})
          nil)
      (if-let [f (safe-resolve 'hive-mcp.knowledge-graph.synth/delete-attr!)]
        (rescue nil (f id attr))
        (do (log/debug "synth deleter fn not resolvable; no-op"
                       {:id id :attr attr})
            nil)))))

(defn make-default-writer
  "Build a destructive-guarded IKgWriter that only accepts :synth/* attrs."
  []
  (->DatahikeKgWriter))

(m/=> make-default-writer [:=> [:cat] [:fn {:error/message "should satisfy IKgWriter"} #(satisfies? p/IKgWriter %)]])
