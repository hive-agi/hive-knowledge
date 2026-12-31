;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.memory.search-adt
  "Closed ADT for smart-search hit variants.

   Variants:
   - :hit/vector  vanilla vector-similarity hit (has :distance)
   - :hit/tag     tag-intersection hit (has :matched-tags)
   - :hit/kg      KG-neighbor expansion hit (has :seed-id)
   - :hit/cluster post-dedup representative wrapping a duplicate group

   Why an ADT:
   - The four hit kinds carry different metadata; treating them as one
     amorphous map blends sources and lets bugs hide (e.g. the dedup
     collapse caused by an empty :preview field on vanilla hits).
   - adt-case forces exhaustive handling at compile time.

   The ADT does not replace the legacy plain-map results returned to
   the MCP caller — it is an internal pipeline currency. `from-vanilla`
   /`from-tag`/`from-kg` lift legacy maps into ADT values; `to-result-map`
   lowers an ADT (or cluster) back to the JSON-serialised shape the
   MCP layer already understands."
  (:require [hive-dsl.adt :as adt :refer [defadt]]
            [malli.core :as m]))

(defadt SearchHit
  "Smart-search internal hit variants."
  [:hit/vector  {:id string?}]
  [:hit/tag     {:id string?}]
  [:hit/kg      {:id string?}]
  [:hit/cluster {:representative map?}])

(defn from-vanilla
  "Lift a legacy vanilla search-result map into a :hit/vector ADT.
   Preserves the original map under :payload for round-trip lowering."
  [r]
  (search-hit :hit/vector {:id (:id r)
                           :payload r}))

(defn from-tag
  "Lift a tag-enrichment hit into a :hit/tag ADT.
   matched-tags : seq of tag strings that intersected the query."
  [r matched-tags]
  (search-hit :hit/tag {:id (:id r)
                        :payload (assoc r :matched-tags (vec matched-tags))}))

(defn from-kg
  "Lift a KG-expansion hit into a :hit/kg ADT.
   seed-id : the vanilla/tag hit that seeded the KG traversal."
  [r seed-id]
  (search-hit :hit/kg {:id (:id r)
                       :payload (assoc r :kg-seed seed-id)}))

(defn cluster-of
  "Wrap a sequence of duplicate hits as a :hit/cluster.
   representative : the hit kept after dedup pick-richest.
   members        : full duplicate group (for telemetry / future reranking)."
  [representative members]
  (search-hit :hit/cluster {:representative representative
                            :members (vec members)
                            :id (or (:id representative)
                                    (some :id members))}))

(defn payload
  "Extract the legacy result map from any :hit/* ADT.
   For :hit/cluster, returns the representative's payload."
  [hit]
  (case (:adt/variant hit)
    :hit/cluster (recur (:representative hit))
    (:hit/vector :hit/tag :hit/kg) (:payload hit)
    nil))

(defn hit-id
  "Stable id for any hit variant. Falls back through
   :id → :payload :id → nil."
  [hit]
  (or (:id hit)
      (:id (payload hit))))

(defn to-result-map
  "Lower an ADT hit to the legacy plain-map shape the MCP layer
   serializes to JSON. Adds :source marker (\"vanilla\"|\"tag\"|\"kg\")
   for provenance debugging."
  [hit]
  (let [base (payload hit)]
    (case (:adt/variant hit)
      :hit/vector  (assoc base :source "vanilla")
      :hit/tag     (assoc base :source "tag")
      :hit/kg      (assoc base :source "kg")
      :hit/cluster (let [rep (:representative hit)]
                     (assoc (to-result-map rep)
                            :cluster-size (count (:members hit))))
      base)))

(def HitVariant
  "The closed SearchHit variant vocabulary."
  [:enum :hit/vector :hit/tag :hit/kg :hit/cluster])

(def Hit
  "Any SearchHit ADT value: tagged with its type and one closed variant."
  [:map
   [:adt/type [:= :SearchHit]]
   [:adt/variant HitVariant]])

(def ResultMap
  "A legacy plain result map (the shape the MCP layer serializes)."
  [:maybe [:map-of :any :any]])

(m/=> from-vanilla
      [:=> [:cat ResultMap]
       [:and Hit [:map [:adt/variant [:= :hit/vector]] [:payload ResultMap]]]])

(m/=> from-tag
      [:=> [:cat ResultMap [:maybe [:sequential :string]]]
       [:and Hit [:map [:adt/variant [:= :hit/tag]]
                  [:payload [:map [:matched-tags [:vector :string]]]]]]])

(m/=> from-kg
      [:=> [:cat ResultMap :any]
       [:and Hit [:map [:adt/variant [:= :hit/kg]]
                  [:payload [:map [:kg-seed :any]]]]]])

(m/=> cluster-of
      [:=> [:cat ResultMap [:maybe [:sequential ResultMap]]]
       [:and Hit [:map [:adt/variant [:= :hit/cluster]] [:members [:vector :any]]]]])

(m/=> payload [:=> [:cat ResultMap] :any])

(m/=> hit-id [:=> [:cat ResultMap] :any])

(m/=> to-result-map [:=> [:cat ResultMap] :any])
