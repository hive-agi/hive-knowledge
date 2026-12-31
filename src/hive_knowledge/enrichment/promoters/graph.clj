;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.enrichment.promoters.graph
  "L1→L2 promotion: derive graph relationships from L1 facts + KG edges.

   Pure calculation, zero IO. Composes activation, similarity, and
   clustering functions from graph.activation and graph.similarity.

   Reuses (all pure):
     :sg/adjacency  (activation/build-weighted-adjacency)
     :sg/activate   (activation/activate)
     :sg/threshold  (activation/threshold-subgraph)
     :sg/cluster    (activation/label-propagation)
     :sg/groups     (activation/group-clusters)
     :gs/find-similar (similarity/find-structurally-similar)"
  (:require [hive-knowledge.enrichment.data :as data]
            [hive-knowledge.graph.activation :as act]
            [hive-dsl.result :as r]
            [clojure.string]
            [malli.core :as m]))

;; =============================================================================
;; L1 → Edge Inference (Pure)
;; =============================================================================

(defn- ns-graph->edges
  "Infer :depends-on edges from ns-graph require declarations.
   Returns [{:from ns-a :to ns-b :relation :depends-on :confidence 0.9}]."
  [ns-graph]
  (->> ns-graph
       (mapcat (fn [[ns-name {:keys [requires]}]]
                 (map (fn [req-ns]
                        {:from       (str ns-name)
                         :to         (str req-ns)
                         :relation   :depends-on
                         :confidence 0.9})
                      (or requires []))))
       vec))

(defn- call-sites->edges
  "Infer :depends-on edges from call-site relationships.
   Returns [{:from caller-ns :to callee-ns :relation :depends-on :confidence 0.8}]."
  [call-sites]
  (->> call-sites
       (keep (fn [{:keys [caller callee]}]
               (when (and caller callee)
                 (let [caller-ns (first (clojure.string/split (str caller) #"/"))
                       callee-ns (first (clojure.string/split (str callee) #"/"))]
                   (when (not= caller-ns callee-ns)
                     {:from       caller-ns
                      :to         callee-ns
                      :relation   :depends-on
                      :confidence 0.8})))))
       ;; Deduplicate
       (group-by (juxt :from :to))
       vals
       (map first)
       vec))

;; =============================================================================
;; Similarity Query (Pure from pre-built index)
;; =============================================================================

(defn- find-similar-for-nodes
  "Find structurally similar entries for top activated nodes.
   Uses similarity fn if provided, else returns empty."
  [node-ids similarity-fn limit]
  (if similarity-fn
    (->> node-ids
         (take 5)
         (mapcat (fn [nid]
                   (r/guard Exception []
                            (let [results (similarity-fn nid {:threshold 0.3 :limit limit})]
                              (map #(assoc % :source-node nid) results)))))
         (group-by :node-id)
         vals
         (map first) ; deduplicate by node-id
         vec)
    []))

;; =============================================================================
;; Public API
;; =============================================================================

(defn promote-to-l2
  "Derive L2 graph relationships from L1 facts + KG edges + semantic seeds.

   Pipeline:
   1. Infer edges from ns-graph requires + call-sites
   2. Combine with provided KG edges
   3. Build weighted adjacency
   4. Spread activation from semantic seeds
   5. Threshold subgraph
   6. Community detection (label-propagation + group-clusters)
   7. Find similar entries for top nodes (optional)

   Arguments:
     l1-facts       — L1Facts from collectors
     kg-edges       — vec of KG edge maps [{:from :to :relation :confidence}]
     semantic-seeds — {node-id score} from semantic collector
     opts           — optional {:similarity-fn fn, :max-nodes int, :damping float}

   Returns: L2Relations ADT"
  [l1-facts kg-edges semantic-seeds & [opts]]
  (let [{:keys [similarity-fn max-nodes damping]
         :or {max-nodes 50 damping 0.85}} opts

        ;; Step 1: Infer edges from L1
        ns-edges   (ns-graph->edges (:ns-graph l1-facts))
        call-edges (call-sites->edges (:call-sites l1-facts))

        ;; Step 2: Combine all edges
        all-edges (concat kg-edges ns-edges call-edges)

        ;; Step 3: Build adjacency
        adjacency (act/build-weighted-adjacency all-edges)

        ;; Step 4: Spread activation
        activation-map (if (seq semantic-seeds)
                         (act/activate adjacency semantic-seeds
                                       {:damping    damping
                                        :max-nodes  max-nodes})
                         {})

        ;; Step 5+6: Cluster
        clusters (when (seq activation-map)
                   (act/group-clusters adjacency activation-map))

        ;; Step 7: Find similar (optional)
        top-nodes (take 5 (map key (sort-by val > activation-map)))
        similar   (find-similar-for-nodes top-nodes similarity-fn 5)]

    (data/make-l2-relations
     {:subgraph activation-map
      :similar  similar
      :clusters (or clusters [])
      :bridges  []}))) ; bridges computed via digest/find-bridges if needed

(m/=> promote-to-l2 [:=> [:cat :any [:maybe [:sequential :map]] [:maybe [:map-of :any number?]] [:? [:maybe [:map [:similarity-fn {:optional true} [:maybe ifn?]]
                                                                                                   [:max-nodes {:optional true} [:maybe pos-int?]]
                                                                                                   [:damping {:optional true} [:maybe number?]]]]]]
                    data/L2Relations])
