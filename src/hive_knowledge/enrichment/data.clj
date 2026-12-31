;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.enrichment.data
  "ADT constructors, predicates, and projections for the enrichment pipeline.

   Published language shared across all enrichment layers:
     Seed           — query intent + scope + paths + depth
     L1Facts        — structural forms, ns-graph, call-sites
     L2Relations    — subgraph, similar entries, clusters, bridges
     L3Context      — decisions, conventions, axioms, exemplars
     EnrichedContext — fully assembled dispatch-ready context

   PURE — zero IO, zero side effects, zero dependencies."
  (:require [malli.core :as m]))

;; =============================================================================
;; Type Tags
;; =============================================================================

(def ^:const type-seed            ::seed)
(def ^:const type-l1-facts        ::l1-facts)
(def ^:const type-l2-relations    ::l2-relations)
(def ^:const type-l3-context      ::l3-context)
(def ^:const type-enriched-context ::enriched-context)

;; =============================================================================
;; Depth Presets
;; =============================================================================

(def depth-presets
  "Budget presets per depth level (approximate char limits)."
  {:shallow {:file-limit 5   :form-limit 50   :budget 2000}
   :medium  {:file-limit 20  :form-limit 200  :budget 5000}
   :deep    {:file-limit 100 :form-limit 1000 :budget 15000}})

;; =============================================================================
;; Schemas (value objects of the published language)
;; =============================================================================

(def Depth
  "A depth level. Callers may pass a string or nil; an unknown level resolves
   to the :medium preset."
  [:maybe [:or :keyword :string]])

(def DepthPreset
  "One depth-presets row."
  [:map [:file-limit pos-int?] [:form-limit pos-int?] [:budget pos-int?]])

(def Seed
  "A constructed Seed."
  [:map
   [:type [:= ::seed]]
   [:query [:string {:min 1}]]
   [:scope :any]
   [:paths [:vector :any]]
   [:depth :keyword]
   [:budget :int]
   [:project-id {:optional true} :any]])

(def SeedInput
  "make-seed input: a non-blank :query is required (asserted by :pre)."
  [:map
   [:query [:string {:min 1}]]
   [:scope {:optional true} [:maybe :string]]
   [:paths {:optional true} [:maybe [:sequential :string]]]
   [:depth {:optional true} [:maybe [:enum :shallow :medium :deep "shallow" "deep"]]]
   [:budget {:optional true} [:maybe :int]]
   [:project-id {:optional true} [:maybe :string]]])

(def L1Facts
  [:map
   [:type [:= ::l1-facts]]
   [:forms [:vector :any]]
   [:ns-graph :map]
   [:call-sites [:vector :any]]
   [:file-count :int]])

(def L2Relations
  [:map
   [:type [:= ::l2-relations]]
   [:subgraph :map]
   [:similar [:vector :any]]
   [:clusters [:vector :any]]
   [:bridges [:vector :any]]])

(def L3Context
  [:map
   [:type [:= ::l3-context]]
   [:decisions [:vector :any]]
   [:conventions [:vector :any]]
   [:axioms [:vector :any]]
   [:exemplars [:vector :any]]])

(def EnrichedContext
  [:map
   [:type [:= ::enriched-context]]
   [:seed :any]
   [:l1 :any]
   [:l2 :any]
   [:l3 :any]
   [:kg-node-ids [:vector :any]]
   [:ctx-refs :map]
   [:summary :string]])

(def ^:private SeqOrNil [:maybe [:sequential :any]])

(defn resolve-depth
  "Resolve depth keyword to preset map. Defaults to :medium."
  [depth]
  (get depth-presets (keyword (or depth :medium)) (:medium depth-presets)))

(m/=> resolve-depth [:=> [:cat Depth] DepthPreset])

;; =============================================================================
;; Constructors
;; =============================================================================

(defn make-seed
  "Construct a Seed — the query intent driving enrichment.

   Required: :query (string)
   Optional: :scope, :paths (vec of strings), :depth (:shallow/:medium/:deep),
             :budget (int, override char budget)"
  [{:keys [query scope paths depth budget] :as m}]
  {:pre [(string? query) (seq query)]}
  (let [depth-preset (resolve-depth depth)]
    (-> {:type   type-seed
         :query  query
         :scope  (or scope nil)
         :paths  (vec (or paths []))
         :depth  (keyword (or depth :medium))
         :budget (or budget (:budget depth-preset))}
        (merge (select-keys m [:project-id])))))

(m/=> make-seed [:=> [:cat SeedInput] Seed])

(defn make-l1-facts
  "Construct L1Facts — structural analysis output.

   :forms      — vec of form maps from outline/search-forms
   :ns-graph   — {ns-name {:requires [ns ...] :imports [...]}}
   :call-sites — vec of {:caller :callee :file :line}
   :file-count — number of files analyzed"
  [{:keys [forms ns-graph call-sites file-count]}]
  {:type       type-l1-facts
   :forms      (vec (or forms []))
   :ns-graph   (or ns-graph {})
   :call-sites (vec (or call-sites []))
   :file-count (or file-count 0)})

(m/=> make-l1-facts [:=> [:cat [:map [:forms {:optional true} SeqOrNil]
                                     [:ns-graph {:optional true} [:maybe :map]]
                                     [:call-sites {:optional true} SeqOrNil]
                                     [:file-count {:optional true} [:maybe :int]]]]
                     L1Facts])

(defn make-l2-relations
  "Construct L2Relations — graph-derived relationships.

   :subgraph — {node-id score} activation map
   :similar  — [{:node-id :score :details}]
   :clusters — [{:cluster-id :nodes :size}]
   :bridges  — [{:node-id :bridge-score}]"
  [{:keys [subgraph similar clusters bridges]}]
  {:type     type-l2-relations
   :subgraph (or subgraph {})
   :similar  (vec (or similar []))
   :clusters (vec (or clusters []))
   :bridges  (vec (or bridges []))})

(m/=> make-l2-relations [:=> [:cat [:map [:subgraph {:optional true} [:maybe :map]]
                                         [:similar {:optional true} SeqOrNil]
                                         [:clusters {:optional true} SeqOrNil]
                                         [:bridges {:optional true} SeqOrNil]]]
                         L2Relations])

(defn make-l3-context
  "Construct L3Context — KG memory entries ranked by relevance.

   :decisions   — [{:id :content :type :tags :score}]
   :conventions — [{:id :content :type :tags :score}]
   :axioms      — [{:id :content :type :tags :score}]
   :exemplars   — [{:file :forms :reason}]"
  [{:keys [decisions conventions axioms exemplars]}]
  {:type        type-l3-context
   :decisions   (vec (or decisions []))
   :conventions (vec (or conventions []))
   :axioms      (vec (or axioms []))
   :exemplars   (vec (or exemplars []))})

(m/=> make-l3-context [:=> [:cat [:map [:decisions {:optional true} SeqOrNil]
                                       [:conventions {:optional true} SeqOrNil]
                                       [:axioms {:optional true} SeqOrNil]
                                       [:exemplars {:optional true} SeqOrNil]]]
                       L3Context])

(defn make-enriched-context
  "Construct EnrichedContext — the final pipeline output.

   :seed        — original Seed
   :l1          — L1Facts
   :l2          — L2Relations
   :l3          — L3Context
   :kg-node-ids — vec of KG node IDs for context-reconstruct
   :ctx-refs    — {category ctx-id} for ling dispatch
   :summary     — structured briefing string"
  [{:keys [seed l1 l2 l3 kg-node-ids ctx-refs summary]}]
  {:type        type-enriched-context
   :seed        seed
   :l1          l1
   :l2          l2
   :l3          l3
   :kg-node-ids (vec (or kg-node-ids []))
   :ctx-refs    (or ctx-refs {})
   :summary     (or summary "")})

(m/=> make-enriched-context [:=> [:cat [:map [:seed {:optional true} :any]
                                             [:l1 {:optional true} :any]
                                             [:l2 {:optional true} :any]
                                             [:l3 {:optional true} :any]
                                             [:kg-node-ids {:optional true} SeqOrNil]
                                             [:ctx-refs {:optional true} [:maybe :map]]
                                             [:summary {:optional true} [:maybe :string]]]]
                             EnrichedContext])

;; =============================================================================
;; Predicates
;; =============================================================================

(defn seed? [x]            (and (map? x) (= type-seed (:type x))))
(defn l1-facts? [x]        (and (map? x) (= type-l1-facts (:type x))))
(defn l2-relations? [x]    (and (map? x) (= type-l2-relations (:type x))))
(defn l3-context? [x]      (and (map? x) (= type-l3-context (:type x))))
(defn enriched-context? [x] (and (map? x) (= type-enriched-context (:type x))))

(m/=> seed? [:=> [:cat :any] :boolean])
(m/=> l1-facts? [:=> [:cat :any] :boolean])
(m/=> l2-relations? [:=> [:cat :any] :boolean])
(m/=> l3-context? [:=> [:cat :any] :boolean])
(m/=> enriched-context? [:=> [:cat :any] :boolean])

;; =============================================================================
;; Projections
;; =============================================================================

(defn context->dispatch-refs
  "Project an EnrichedContext to the shape needed for ling dispatch.
   Returns {:ctx-refs {...} :kg-node-ids [...]}."
  [ctx]
  {:pre [(enriched-context? ctx)]}
  (select-keys ctx [:ctx-refs :kg-node-ids]))

(m/=> context->dispatch-refs [:=> [:cat EnrichedContext]
                              [:map [:ctx-refs :map] [:kg-node-ids [:vector :any]]]])

(defn seed->file-limit
  "Extract the file limit from seed's depth preset."
  [seed]
  (:file-limit (resolve-depth (:depth seed))))

(m/=> seed->file-limit [:=> [:cat [:maybe [:map [:depth {:optional true} Depth]]]] pos-int?])

(defn seed->form-limit
  "Extract the form limit from seed's depth preset."
  [seed]
  (:form-limit (resolve-depth (:depth seed))))

(m/=> seed->form-limit [:=> [:cat [:maybe [:map [:depth {:optional true} Depth]]]] pos-int?])

(defn l1-top-forms
  "Return top N forms from L1Facts, sorted by complexity desc."
  [l1 n]
  (->> (:forms l1)
       (sort-by #(get-in % [:complexity :total] 0) >)
       (take n)
       vec))

(m/=> l1-top-forms [:=> [:cat [:maybe [:map [:forms {:optional true}
                                             [:maybe [:sequential [:map [:complexity {:optional true}
                                                                         [:maybe [:map [:total {:optional true} number?]]]]]]]]]]
                         :int]
                    [:vector :map]])

(defn l2-top-nodes
  "Return top N node IDs from L2 subgraph by activation score."
  [l2 n]
  (->> (:subgraph l2)
       (sort-by val >)
       (take n)
       (mapv key)))

(m/=> l2-top-nodes [:=> [:cat [:maybe [:map [:subgraph {:optional true} [:maybe [:map-of :any number?]]]]] :int]
                    [:vector :any]])

(defn l3-all-entries
  "Concatenate all L3 entries in priority order: axioms > decisions > conventions."
  [l3]
  (concat (:axioms l3) (:decisions l3) (:conventions l3)))

(m/=> l3-all-entries [:=> [:cat [:maybe [:map [:axioms {:optional true} SeqOrNil]
                                             [:decisions {:optional true} SeqOrNil]
                                             [:conventions {:optional true} SeqOrNil]]]]
                      [:sequential :any]])
