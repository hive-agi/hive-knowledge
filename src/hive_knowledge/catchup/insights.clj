;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.catchup.insights
  "KG insights assembly for catchup enrichment.

   Responsibility: Compose KG traversal + grounding results into
   a high-level insights summary. Resolve bare ID vectors to
   content previews for human readability.

   Extracted from catchup.enrichment (SRP split)."
  (:require [hive-knowledge.catchup.resolve :as resolve]
            [hive-knowledge.catchup.kg-traversal :as kg-traversal]
            [hive-knowledge.catchup.grounding :as grounding]
            [hive-dsl.result :refer [rescue rescue-fn]]
            [taoensso.timbre :as log]
            [malli.core :as m]))

;; =============================================================================
;; Constants
;; =============================================================================

(def ^:private preview-len
  "Max chars for content preview in resolved nodes."
  120)

(def ^:private max-resolve-ids
  "Cap on node IDs to resolve per category."
  10)

(def ^:private enrichable-keys
  "Insight keys whose bare IDs get resolved to previews."
  [:session-derived :related-decisions])

;; =============================================================================
;; ID Resolution (IMemoryStore boundary — backend-agnostic)
;; =============================================================================

(defn- entry->preview
  "Memory entry -> preview map."
  [id {:keys [content type tags]}]
  (let [s (str (or content ""))]
    {:id      id
     :type    (name (or type "note"))
     :preview (subs s 0 (min (count s) preview-len))
     :tags    (vec (or tags []))}))

(defn resolve-ids-to-previews
  "Batch-fetch memory entries by IDs via the IMemoryStore facade, return
   preview maps. Backend-agnostic — works with any IMemoryStore impl
   (Milvus, Qdrant, Chroma, …).

   Prefers vectordb.facade/get-entries-by-ids: a single RPC when the active
   store implements IMemoryStoreBatch, otherwise an internal per-item loop.
   This collapses the original N-round-trip stall in catchup enrichment.

   Falls back to vectordb.facade/get-entry-by-id (per-item through the
   protocol) only if the batch symbol isn't resolvable — e.g. an older
   hive-mcp checkout without get-entries-by-ids."
  [ids]
  (when (seq ids)
    (let [truncated (vec (take max-resolve-ids ids))]
      (if-let [get-entries (resolve/try-resolve-sym
                            'hive-mcp.vectordb.facade/get-entries-by-ids)]
        (let [entries (rescue nil (get-entries truncated))
              by-id   (into {} (map (juxt :id identity)) (or entries []))]
          (vec (keep #(when-let [entry (get by-id %)]
                        (entry->preview % entry))
                     truncated)))
        (when-let [get-entry (resolve/try-resolve-sym
                              'hive-mcp.vectordb.facade/get-entry-by-id)]
          (->> truncated
               (keep (rescue-fn #(when-let [entry (get-entry %)]
                                   (entry->preview % entry))))
               vec))))))

(defn- try-enrich-key
  "Resolve bare IDs for one insight key, falling back to originals."
  [insights k]
  (if-let [ids (seq (get insights k))]
    (assoc insights k (or (resolve-ids-to-previews ids) (vec ids)))
    insights))

(defn enrich-kg-insights
  "Post-process kg-insights: resolve bare ID vectors to content previews."
  [insights]
  (when insights
    (reduce try-enrich-key insights enrichable-keys)))

;; =============================================================================
;; Synthetic Nodes Summary
;; =============================================================================

(defn format-synthetic-summary
  "Convert a raw synthetic node map to a summary descriptor."
  [s]
  {:id         (or (:kg-synthetic/id s) (:db/id s))
   :type       (some-> (:kg-synthetic/type s) name)
   :label      (:kg-synthetic/label s)
   :members    (count (or (:kg-synthetic/members s) []))
   :confidence (:kg-synthetic/confidence s)})

(def ^:private default-conductance-threshold
  "Drop synth-* clusters whose stored conductance exceeds this. Synthetics
   without a stored value pass through (treat as unscored — backfill drives
   the decision). 0.6 is loose; flips to noise above this in practice."
  0.6)

(defn- conductance-filter
  "Apply :kg-synthetic/conductance threshold to a synthetic seq. Defaults to
   `default-conductance-threshold`. Returns {:kept seq :dropped int}."
  [synthetics threshold]
  (if-let [filt (resolve/try-resolve-sym 'hive-knowledge.graph.synthetic-quality/filter-by-conductance)]
    (let [kept (filt synthetics threshold)]
      {:kept kept :dropped (- (count synthetics) (count kept))})
    {:kept synthetics :dropped 0}))

(defn get-synthetic-nodes-summary
  "Query existing synthetic L3 nodes for the project scope.
   Returns a summary of emergent patterns detected by the emergence system.

   GAV2-X.3: applies a conductance filter — synthetics with stored
   :kg-synthetic/conductance above the threshold are dropped before
   sort/take. Unscored synthetics pass through. The returned :total
   reflects pre-filter count; :filtered-out exposes how many were dropped."
  ([project-id]
   (get-synthetic-nodes-summary project-id default-conductance-threshold))
  ([project-id threshold]
   (try
     (when-let [get-all (resolve/try-resolve-sym 'hive-knowledge.graph.synthetic/get-all-synthetics)]
       (let [synthetics (get-all project-id)
             total (count synthetics)]
         (when (pos? total)
           (let [{:keys [kept dropped]} (conductance-filter synthetics threshold)
                 sorted (->> kept
                             (sort-by #(or (:kg-synthetic/confidence %) 0) >)
                             (take 10)
                             (mapv format-synthetic-summary))]
             (cond-> {:total total
                      :synthetics sorted}
               (pos? dropped) (assoc :filtered-out dropped
                                     :conductance-threshold threshold))))))
     (catch Exception e
       (log/debug "synthetic nodes query failed:" (.getMessage e))
       nil))))

;; =============================================================================
;; High-Level KG Insights Assembly
;; =============================================================================

(defn gather-kg-insights
  "Gather high-level KG insights for the catchup summary.
   Composes results from kg-traversal and grounding modules."
  [decisions-meta conventions-meta sessions-meta project-id
   & [{:keys [pre-kg-stats pre-stale-files]}]]
  (try
    (let [edge-stats (resolve/resolve! 'hive-mcp.knowledge-graph.edges/edge-stats)
          top-stale-files (resolve/resolve! 'hive-mcp.knowledge-graph.disc/top-stale-files)
          kg-stats (or pre-kg-stats (edge-stats))
          edge-count (:total-edges kg-stats)
          by-relation (:by-relation kg-stats)

          session-ids (mapv :id sessions-meta)
          decision-ids (mapv :id decisions-meta)

          f-sessions-related (future (kg-traversal/find-related-via-session-summaries session-ids project-id))
          f-decisions-related (future (kg-traversal/find-related-decisions-via-kg decision-ids project-id))
          f-grounding (future (grounding/check-grounding-freshness project-id
                                                                    {:max-age-days 7
                                                                     :limit 20
                                                                     :timeout-ms 5000}))
          f-stale-files (when-not pre-stale-files
                          (future
                            (try
                              (top-stale-files :n 10 :project-id project-id :threshold 0.5)
                              (catch Exception e
                                (log/debug "KG insights stale-files query failed:" (.getMessage e))
                                []))))
          related-from-sessions (deref f-sessions-related 10000 [])
          related-decisions (deref f-decisions-related 10000 [])
          grounding-check (deref f-grounding 10000 {:stale-count 0})

          all-entries (concat decisions-meta conventions-meta)
          contradictions (->> all-entries
                              (filter #(seq (get-in % [:kg :contradicts])))
                              (mapv #(select-keys % [:id :P :kg])))
          superseded (->> all-entries
                          (filter #(seq (get-in % [:kg :superseded-by])))
                          (mapv #(select-keys % [:id :P :kg])))
          with-deps (->> all-entries
                         (filter #(or (seq (get-in % [:kg :depends-on]))
                                      (seq (get-in % [:kg :depended-by]))))
                         (count))

          stale-files (or pre-stale-files
                          (deref f-stale-files 10000 []))]

      (cond-> {:edge-count edge-count}
        (seq by-relation) (assoc :by-relation by-relation)
        (seq contradictions) (assoc :contradictions (vec (take 5 contradictions)))
        (seq superseded) (assoc :superseded (vec (take 5 superseded)))
        (pos? with-deps) (assoc :dependency-chains with-deps)
        (seq related-from-sessions) (assoc :session-derived related-from-sessions)
        (seq related-decisions) (assoc :related-decisions related-decisions)
        (pos? (:stale-count grounding-check))
        (assoc :grounding-warnings (update grounding-check :stale-entries #(vec (take 10 (or % [])))))
        (seq stale-files) (assoc :stale-files (vec (take 5 stale-files)))))
    (catch Exception e
      (log/warn "KG insights gathering failed:" (.getMessage e))
      {:edge-count 0 :error (.getMessage e)})))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Preview
  "A resolved node preview."
  [:map [:id :any] [:type :string] [:preview :string] [:tags [:vector :any]]])

(def SyntheticSummary
  "One synthetic-node summary descriptor."
  [:map
   [:id :any]
   [:type [:maybe :string]]
   [:label :any]
   [:members nat-int?]
   [:confidence :any]])

(def ^:private SyntheticNode
  "Raw synthetic node; every field may be absent or nil (the summary
   tolerates both). :kg-synthetic/type is a keyword or string (it is `name`d)."
  [:map
   [:kg-synthetic/id {:optional true} [:maybe [:string {:gen/elements ["s1" "s2"]}]]]
   [:db/id {:optional true} [:maybe :int]]
   [:kg-synthetic/type {:optional true} [:maybe [:or [:keyword {:gen/elements [:cluster :bridge]}] :string]]]
   [:kg-synthetic/label {:optional true} :any]
   [:kg-synthetic/members {:optional true} [:maybe [:sequential {:gen/max 3} :any]]]
   [:kg-synthetic/confidence {:optional true} [:maybe number?]]])

(def ^:private EntryMeta [:map [:id {:optional true} :any]])

(m/=> resolve-ids-to-previews [:=> [:cat [:maybe [:sequential :any]]] [:maybe [:vector Preview]]])
(m/=> enrich-kg-insights [:=> [:cat [:maybe :map]] [:maybe :map]])
(m/=> format-synthetic-summary [:=> [:cat SyntheticNode] SyntheticSummary])
(m/=> get-synthetic-nodes-summary
      [:function
       [:=> [:cat [:maybe :string]]
        [:maybe [:map [:total pos-int?] [:synthetics [:vector SyntheticSummary]]]]]
       [:=> [:cat [:maybe :string] number?]
        [:maybe [:map [:total pos-int?] [:synthetics [:vector SyntheticSummary]]]]]])
(m/=> gather-kg-insights
      [:=> [:cat [:sequential EntryMeta] [:sequential EntryMeta] [:sequential EntryMeta] [:maybe :string]
            [:? [:maybe [:map [:pre-kg-stats {:optional true} [:maybe :map]]
                         [:pre-stale-files {:optional true} [:maybe [:sequential :any]]]]]]]
       [:map [:edge-count [:maybe :int]]]])
