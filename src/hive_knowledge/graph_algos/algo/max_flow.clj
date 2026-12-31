;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.max-flow
  "Max-flow / min-cut via jgrapht EdmondsKarp.

   Upgrades carto_cut_edges: edge-count heuristic → true min-cut capacity
   between candidate ns groups. Lower min-cut = cleaner extraction boundary.

   For dense graphs, swap EdmondsKarpMFImpl for PushRelabelMFImpl — same
   MaximumFlowAlgorithm interface, O(V²·√E) vs O(V·E²)."
  (:require [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-dsl.result :as r]
            [hive-knowledge.graph-algos.schema :as gs]
            [malli.core :as m])
  (:import [org.jgrapht.alg.flow EdmondsKarpMFImpl PushRelabelMFImpl]
           [org.jgrapht.alg.interfaces MinimumSTCutAlgorithm]))

(defn- ^EdmondsKarpMFImpl edmonds-karp [g] (EdmondsKarpMFImpl. g))
(defn- ^PushRelabelMFImpl push-relabel [g] (PushRelabelMFImpl. g))

(defn min-cut
  "Compute max-flow / min-cut between source and sink in the edge graph.

   Returns Result<{:flow-value double
                   :source-partition #{node ...}
                   :sink-partition   #{node ...}
                   :cut-edges        [{:from :to :weight}]}>.

   opts:
     :algo :edmonds-karp | :push-relabel — default :edmonds-karp"
  ([edges weight-fn source sink]
   (min-cut edges weight-fn source sink nil))
  ([edges weight-fn source sink {:keys [algo] :or {algo :edmonds-karp}}]
   (r/rescue (r/err :max-flow/compute-failed)
     (let [g       (adapters/edges->jgrapht edges weight-fn)
           ;; case erases the static type of its branches; without this hint
           ;; every solver call below resolves by reflection.
           ^MinimumSTCutAlgorithm
           solver  (case algo
                     :edmonds-karp (edmonds-karp g)
                     :push-relabel (push-relabel g)
                     (edmonds-karp g))
           flow    (.calculateMinCut solver source sink)
           src-set (into #{} (.getSourcePartition solver))
           snk-set (into #{} (.getSinkPartition solver))
           cut-edges
           (->> (.getCutEdges solver)
                (map (fn [e]
                       {:from   (.getEdgeSource g e)
                        :to     (.getEdgeTarget g e)
                        :weight (.getEdgeWeight g e)}))
                vec)]
       (r/ok {:flow-value       (double flow)
              :source-partition src-set
              :sink-partition   snk-set
              :cut-edges        cut-edges
              :algo             algo})))))

(m/=> min-cut [:function
               [:=> [:cat gs/Arcs gs/WeightFn :any :any] gs/MinCutResult]
               [:=> [:cat gs/Arcs gs/WeightFn :any :any gs/Opts] gs/MinCutResult]])

(defn group-min-cut
  "Compute the min-cut capacity between two NODE SETS (not single nodes).

   Trick: inject super-source connected to all source-group nodes with
   ∞-capacity edges, super-sink connected from all sink-group nodes
   similarly. Min-cut value across the super-source/super-sink = cohesion
   capacity between the groups, which is what carto_cut_edges actually
   needs for ns-extraction decisions."
  ([edges weight-fn source-group sink-group]
   (group-min-cut edges weight-fn source-group sink-group nil))
  ([edges weight-fn source-group sink-group opts]
   (let [super-src ::super-source
         super-snk ::super-sink
         inf       1.0E12
         injected
         (concat edges
                 (for [n source-group]
                   {:from super-src :to n :relation :super :confidence inf})
                 (for [n sink-group]
                   {:from n :to super-snk :relation :super :confidence inf}))
         w-fn'    (fn [rel]
                    (if (= :super rel) inf (weight-fn rel)))]
     (min-cut injected w-fn' super-src super-snk opts))))

(m/=> group-min-cut [:function
                     [:=> [:cat gs/Arcs gs/WeightFn [:sequential :any] [:sequential :any]] gs/MinCutResult]
                     [:=> [:cat gs/Arcs gs/WeightFn [:sequential :any] [:sequential :any] gs/Opts] gs/MinCutResult]])
