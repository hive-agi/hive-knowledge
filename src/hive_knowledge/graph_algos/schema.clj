;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.schema
  "Value-object schemas for the graph-algos namespaces, for their `m/=>`
   contracts.

   Every sync algorithm consumes the same arc seq — maps with :from :to
   :relation and an optional :confidence — and a relation weight-fn, and
   answers a hive-dsl Result ({:ok v} | {:error kw ...}). One term, one
   schema: the algo namespaces reference these instead of re-deriving them.

   Generators: node ids generate from a small fixed alphabet so generated
   graphs share endpoints and actually exercise paths, communities and
   scores rather than starving on disjoint nodes. Weights generate from the
   default weight table so both traversable and cut edges appear."
  (:require [malli.core :as m]
            [malli.generator :as mg]))

;;; ============================================================================
;;; Arcs and weight functions — the universal input
;;; ============================================================================

(def NodeId
  "A KG node id. The live KG keys nodes by string id, but the algorithms are
   id-type agnostic (they key maps on the opaque value); :any on purpose."
  :any)

(def Relation
  "An edge relation. Keyword in the live KG; strings are normalized by
   norm-relation in every consumer, so both are accepted."
  [:or :keyword :string])

(def Arc
  "One weighted edge as every sync algo consumes it. :from/:to are required
   (nil endpoints are dropped downstream); :relation may be missing (the
   weight-fn is applied to nil) and :confidence defaults to 1.0. Extra keys
   (e.g. :kg-edge/*) pass through untouched. The generator draws from a
   small node alphabet so generated graphs share endpoints and actually
   form paths and communities."
  [:map {:gen/gen (malli.generator/generator
                   [:map {:closed false}
                    [:from [:enum "a" "b" "c" "d" "e"]]
                    [:to [:enum "a" "b" "c" "d" "e"]]
                    [:relation {:optional true} [:enum :refines :depends-on :implements :relates]]
                    [:confidence {:optional true} [:double {:min 0.1 :max 1.0}]]])}
   [:from :any]
   [:to :any]])

(def Arcs
  "A seq of arcs; see Arc for the generated-graph shape."
  [:sequential Arc])

(def WeightFn
  "relation-kw -> non-negative weight; 0.0 cuts the edge. ifn? — sets,
   keywords and maps are callable. Generates the default weight table as a
   fn (the shape the live adapters/make-default-weights produces)."
  [:fn {:error/message "should be callable"
        :gen/return (fn [rel]
                      (get {:refines 1.0 :depends-on 0.8 :implements 0.7 :relates 0.5}
                           rel 0.3))}
   ifn?])

(def Opts
  "Per-algo option maps are open (unknown keys are ignored downstream)."
  [:maybe [:map]])

;;; ============================================================================
;;; Result shapes — the universal output
;;; ============================================================================

(def Err
  "The err arm of a hive-dsl Result."
  [:map [:error :keyword]])

(defn ok-of
  "A hive-dsl Result whose ok value is SCHEMA."
  [schema]
  [:or [:map [:ok schema]] Err])

(def IntArray
  "A Java int array (primitive kernel output)."
  [:fn {:error/message "should be an int array"}
   #(instance? (Class/forName "[I") %)])

(def DoubleArray
  "A Java double array (primitive kernel output)."
  [:fn {:error/message "should be a double array"}
   #(instance? (Class/forName "[D") %)])

(def CsrBase
  "The keys every CSR projection carries: dense node id assignment.
   :node->idx is derived as (zipmap :idx->node (range)), so it is optional
   in input position — the node-map fns read only :n and :idx->node."
  [:map
   [:n nat-int?]
   [:idx->node [:vector :any]]
   [:node->idx {:optional true} [:map-of :any nat-int?]]])

(def CsrUndirected
  "The undirected CSR shape (see adapters.csr ns docstring)."
  [:and CsrBase
   [:map
    [:xadj IntArray]
    [:adjncy IntArray]
    [:eweights DoubleArray]
    [:degree DoubleArray]
    [:two-m number?]]])

(def CsrDirected
  "The directed CSR shape (see adapters.csr ns docstring)."
  [:and CsrBase
   [:map
    [:out-xadj IntArray]
    [:out-adj IntArray]
    [:out-w DoubleArray]
    [:in-xadj IntArray]
    [:in-adj IntArray]
    [:in-w DoubleArray]]])

(def ObjectArray
  "A Java Object array (edge-snapshot id dictionary, dense id -> node id)."
  [:fn {:error/message "should be an Object array"}
   #(instance? (Class/forName "[Ljava.lang.Object;") %)])

(def EdgeSnapshot
  "The flat-array edge snapshot built by graph-algos.snapshot/build (see its
   ns docstring). Dense ids in [0,n) index every per-node array; row v of
   the symmetric adjacency is [offsets[v], offsets[v+1]) in targets/weights."
  [:map
   [:n nat-int?]
   [:ids ObjectArray]
   [:index [:fn {:error/message "should be a java.util.Map"} #(instance? java.util.Map %)]]
   [:offsets IntArray]
   [:targets IntArray]
   [:weights DoubleArray]
   [:self-weight DoubleArray]
   [:degree DoubleArray]
   [:tie-rank IntArray]
   [:m number?]])

(def LocalMoveResult
  "louvain-csr/local-move answer: a dense community id per dense node."
  [:map
   [:labels IntArray]
   [:iters nat-int?]
   [:moves nat-int?]])

(def ScoreMap
  "{node-id double score}."
  [:map-of :any :double])

(def CountMap
  "{node-id non-negative long}."
  [:map-of :any nat-int?])

(def LabelMap
  "{node-id community-id}. Community ids are ints (leiden/label-propagation)
   or node ids (louvain seeds singletons from the node id)."
  [:map-of :any :any])

(def CommunitiesResult
  "Shared by louvain / leiden / label-propagation detect-communities."
  (ok-of [:map
          [:labels LabelMap]
          [:communities nat-int?]]))

(def ScoresResult
  "Shared by ppr / rwr."
  (ok-of [:map
          [:scores [:map-of :any number?]]
          [:iters nat-int?]
          [:converged? :boolean]]))

(def PathTuple
  "One path step [from rel to]."
  [:vector {:min 3 :max 3} :any])

(def PathResult
  "dijkstra/shortest-path answer: a path of tuples + total cost, or
   {:error :no-path}."
  (ok-of [:map
          [:path [:vector PathTuple]]
          [:cost number?]]))

(def PathsResult
  "yen/k-shortest answer: up to k loopless paths ascending by :cost."
  (ok-of [:map [:paths [:vector [:map
                                 [:path [:vector PathTuple]]
                                 [:cost number?]]]]]))

(def ModularityResult
  "cluster-quality/modularity-q answer."
  (ok-of [:map
          [:q :double]
          [:communities nat-int?]
          [:m number?]]))

(def CommunityConductance
  "conductance answer's best/worst entry."
  [:map [:community :any] [:conductance :double]])

(def ConductanceResult
  "cluster-quality/conductance answer."
  (ok-of [:map
          [:by-community [:map-of :any :double]]
          [:best [:maybe CommunityConductance]]
          [:worst [:maybe CommunityConductance]]
          [:m number?]]))

(def BetweennessResult
  "betweenness/compute answer."
  (ok-of [:map
          [:scores [:map-of :any :double]]
          [:nodes nat-int?]
          [:samples nat-int?]
          [:exact? :boolean]]))

(def HitsResult
  "hits/compute answer."
  (ok-of [:map
          [:hub [:map-of :any :double]]
          [:auth [:map-of :any :double]]
          [:iters nat-int?]
          [:converged? :boolean]]))

(def KcoreResult
  "kcore/compute answer."
  (ok-of [:map
          [:coreness CountMap]
          [:degeneracy nat-int?]
          [:nodes nat-int?]]))

(def TriangleResult
  "triangle/compute answer."
  (ok-of [:map
          [:triangles CountMap]
          [:clustering-coef [:map-of :any :double]]
          [:avg-coef :double]
          [:global-triangles nat-int?]
          [:nodes nat-int?]]))

(def BridgesResult
  "bridges/detect answer."
  (ok-of [:map
          [:bridges [:vector [:map [:from :any] [:to :any] [:weight number?]]]]
          [:cut-vertices [:vector :any]]
          [:components nat-int?]]))

(def LeidenResult
  "leiden/detect-communities answer."
  (ok-of [:map
          [:labels LabelMap]
          [:modularity number?]
          [:communities nat-int?]
          [:levels nat-int?]
          [:iters nat-int?]
          [:refinement [:= :leiden-v1.0]]]))

(def LeidenSweepResult
  "leiden/sweep-resolution answer: the best partition plus its resolution;
   {:error :leiden/sweep-empty} when no resolution produced a partition."
  (ok-of [:map
          [:labels LabelMap]
          [:modularity number?]
          [:communities nat-int?]
          [:resolution number?]]))

(def LouvainResult
  "louvain/detect-communities answer."
  (ok-of [:map
          [:labels LabelMap]
          [:modularity number?]
          [:communities nat-int?]
          [:iters nat-int?]]))

(def LabelPropResult
  "label-propagation/detect-communities answer."
  (ok-of [:map
          [:labels LabelMap]
          [:communities nat-int?]
          [:iters nat-int?]
          [:algo [:= :label-propagation]]]))

(def LinkPrediction
  "One link-prediction candidate."
  [:map
   [:from :any]
   [:to :any]
   [:jaccard :double]
   [:adamic-adar :double]
   [:preferential-attachment :double]])

(def PredictForNodeResult
  "link-prediction/predict-for-node answer."
  (ok-of [:map
          [:seed :any]
          [:candidates [:vector LinkPrediction]]
          [:total nat-int?]]))

(def PredictAllResult
  "link-prediction/predict-all answer (see also its :graph-too-large err)."
  (ok-of [:map
          [:candidates [:vector LinkPrediction]]
          [:total nat-int?]
          [:score :keyword]]))

(def MinCutResult
  "max-flow/min-cut and group-min-cut answer."
  (ok-of [:map
          [:flow-value :double]
          [:source-partition [:set :any]]
          [:sink-partition [:set :any]]
          [:cut-edges [:vector [:map [:from :any] [:to :any] [:weight number?]]]]
          [:algo :keyword]]))

(def EmbeddingsResult
  "node2vec/embed answer; embeddings hold Java double arrays."
  (ok-of [:map
          [:embeddings [:map-of :any DoubleArray]]
          [:dim nat-int?]
          [:nodes nat-int?]
          [:walks nat-int?]]))

(def RankedEntry
  "fuse/rank output entry."
  [:map
   [:id :any]
   [:base :any]
   [:score :double]
   [:explain :map]])

(def RankResult
  "fuse/rank answer (see its :empty-scores err)."
  (ok-of [:vector RankedEntry]))

(def HydrateMode
  [:enum :none :preview :full])

(def HydrateResult
  "hydrate/hydrate answer: ok vec of entry shapes keyed by mode, or
   {:error :invalid-mode}."
  (ok-of [:vector :map]))

(def PersistResult
  "node2vec/persist-to-milvus! answer; {:error :node2vec/milvus-client-unavailable}
   when no milvus client is resolvable."
  (ok-of [:map [:inserted nat-int?]]))

(def RunLabels
  "leiden.kernel run-louvain / run-leiden answer."
  [:map
   [:labels IntArray]
   [:levels nat-int?]
   [:modularity number?]])

(def McpResult
  "An mcp/* handler answer: a hive-dsl Result whose ok value is a map.
   The handlers are the MCP boundary — params arrive as an open map and
   each ok arm is a handler-specific projection map."
  (ok-of [:map]))

(def CorpusResult
  "walks/generate-corpus answer."
  (ok-of [:map
          [:corpus [:vector [:vector :any]]]
          [:nodes [:set :any]]
          [:total-walks nat-int?]]))

(m/=> ok-of [:=> [:cat [:or :keyword vector?]] [:tuple [:= :or] vector? vector?]])
