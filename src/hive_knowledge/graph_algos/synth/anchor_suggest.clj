;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.synth.anchor-suggest
  "Pure helper: pick the natural anchor for a community.

   Strategy: highest in-community degree (sum of weighted edges to other
   community members). Falls back to lex-min id on ties."
  (:require [malli.core :as m]
            [hive-knowledge.graph-algos.synth.schema :as s]))

(defn- in-community-degree
  [member-ids adjacency]
  (let [member-set (set member-ids)]
    (into {}
          (map (fn [id]
                 (let [neighbors (get adjacency id {})
                       weight    (->> neighbors
                                      (filter (fn [[nbr _]] (contains? member-set nbr)))
                                      (map (fn [[_ w]] w))
                                      (reduce + 0.0))]
                   [id weight])))
          member-ids)))

(defn pick-anchor
  "Return the anchor node id for a community.

   member-ids - seq of node ids in the community
   adjacency  - {node-id {neighbor-id weight}}

   Returns highest in-community-degree node id, lex-min on ties; nil
   when member-ids is empty."
  [member-ids adjacency]
  (when (seq member-ids)
    (let [scored (in-community-degree member-ids adjacency)]
      (->> scored
           (sort-by (juxt (comp - val) (comp str key)))
           ffirst))))

;; Adjacency holds every neighbour, in or out of the community, with any
;; numeric weight (summed with +).
(m/=> pick-anchor
      [:=> [:cat [:sequential {:gen/max 5} s/NodeId]
            [:map-of {:gen/max 4} :string
             [:map-of {:gen/max 4} :string [:double {:gen/min 0.0 :gen/max 5.0}]]]]
       [:maybe s/NodeId]])
