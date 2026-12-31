;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.basic-tools.response
  "Agent-facing response shapes for carto-editing MCP tool handlers.

   Pure transformer namespace — no IO, no requiring-resolve.

   Two public functions:

   - `read-outline`   — turns a raw :carto-enrichment effect (from the
                        carto-enrich interceptor) into a flat, action-oriented
                        outline + hints map for the read_file response.

   - `write-impact`   — turns a raw :carto-write-summary effect (stashed by
                        carto-propagate) into a changed-forms + callers-affected
                        summary for the file_write response.

   Design principle: every field must change the agent's next move. If a field
   is decorative, drop it."
  (:require [malli.core :as m]))

;; =============================================================================
;; Read-path: outline + hints
;; =============================================================================

(defn- safe-staleness
  "Normalize staleness-score to a 0.0-1.0 double. Returns 0.0 on nil/invalid."
  [v]
  (cond
    (number? v) (double v)
    :else       0.0))

(defn- form->outline-row
  "Project an enriched form map to a flat outline row.

   Input form shape (from carto-enrich-interceptor build-enrichment):
     {:id :qn :content :callers [...] :callees [...] :implements [...]
      :staleness-score ? :last-grounded ?}

   Output row — agent-first, no redundant fields:
     {:qn :callers :callees :implements :staleness}
   Optional :line/:type/:vis pass through when present on the source form."
  [form]
  (let [qn         (or (:qn form) (:id form))
        n-callers  (count (:callers form))
        n-callees  (count (:callees form))
        n-impls    (count (:implements form))
        staleness  (safe-staleness (:staleness-score form))]
    (cond-> {:qn         qn
             :callers    n-callers
             :callees    n-callees
             :implements n-impls
             :staleness  staleness}
      (some? (:line form))  (assoc :line (:line form))
      (some? (:type form))  (assoc :type (:type form))
      (some? (:vis form))   (assoc :vis (:vis form)))))

(defn- top-risky
  "Return up to `n` forms with the highest caller count.
   Breaks ties alphabetically so output is deterministic."
  [outline n]
  (->> outline
       (filter #(pos? (:callers %)))
       (sort-by (juxt (comp - :callers) :qn))
       (take n)
       (mapv (fn [row]
               {:qn      (:qn row)
                :callers (:callers row)}))))

(defn- recently-edited
  "Forms whose :last-grounded timestamp is within `window-ms` of `now-ms`.
   Returns up to `n` entries sorted newest-first, shaped for the agent."
  [enriched-forms now-ms window-ms n]
  (when (and now-ms window-ms)
    (->> enriched-forms
         (keep (fn [f]
                 (let [ts (:last-grounded f)
                       ms (cond
                            (number? ts)       (long ts)
                            (inst? ts)         (inst-ms ts)
                            :else              nil)]
                   (when (and ms (<= (- now-ms ms) window-ms))
                     {:qn          (or (:qn f) (:id f))
                      :seconds-ago (long (/ (- now-ms ms) 1000))}))))
         (sort-by :seconds-ago)
         (take n)
         vec)))

(defn read-outline
  "Build the agent-facing :carto block from a raw :carto-enrichment effect.

   Arguments:
   - enrichment: map from [:effects :carto-enrichment], expected keys
                 :file :forms :mode :stale? :form-count :truncated? (optional)
   - opts (optional): {:now-ms :recent-window-ms :max-risky :max-recent}

   Returns:
     {:mode         :auto|:full|:minimal
      :outline      [{:qn :callers :callees :implements :staleness ...}]
      :stale?       bool
      :form-count   int
      :hints        {:top-risky [...] :recently-edited [...]}
      :truncated?   bool}

   Pure function."
  ([enrichment] (read-outline enrichment nil))
  ([enrichment {:keys [now-ms recent-window-ms max-risky max-recent]
                :or   {now-ms           (System/currentTimeMillis)
                       recent-window-ms 300000  ;; 5 minutes
                       max-risky        5
                       max-recent       5}}]
   (when (map? enrichment)
     (let [forms   (or (:forms enrichment) [])
           outline (mapv form->outline-row forms)
           risky   (top-risky outline max-risky)
           recent  (recently-edited forms now-ms recent-window-ms max-recent)
           hints   (cond-> {}
                     (seq risky)  (assoc :top-risky risky)
                     (seq recent) (assoc :recently-edited recent))]
       (cond-> {:mode       (or (:mode enrichment) :auto)
                :outline    outline
                :stale?     (boolean (:stale? enrichment))
                :form-count (or (:form-count enrichment) (count forms))}
         (seq hints)          (assoc :hints hints)
         (:truncated? enrichment) (assoc :truncated? true))))))

;; =============================================================================
;; Write-path: inline impact summary
;; =============================================================================

(defn- normalize-sig
  "Flatten a {:old sig :new sig} entry into a compact :old-arity / :new-arity
   shape that the agent can scan at a glance."
  [sig-entry]
  (let [old-sig (:old sig-entry)
        new-sig (:new sig-entry)
        arities (fn [sig]
                  (let [as (:arities sig)]
                    (cond
                      (nil? sig)        :removed
                      (empty? as)       0
                      (= 1 (count as))  (first as)
                      :else             (vec as))))]
    (cond-> {}
      old-sig            (assoc :old-arity (arities old-sig))
      new-sig            (assoc :new-arity (arities new-sig))
      (nil? old-sig)     (assoc :added? true)
      (nil? new-sig)     (assoc :removed? true))))

(defn- callers->risky
  "Shape a caller list for the agent: just :qn + :file + :line.
   Callers input is the vector collected by carto-propagate (:callers-meta)."
  [callers]
  (mapv (fn [c]
          (cond-> {:qn (or (:qn c) (:name c) (:id c))}
            (:file c) (assoc :file (:file c))
            (:line c) (assoc :line (:line c))))
        callers))

(defn write-impact
  "Build the inline :carto-impact block from a raw :carto-write-summary effect.

   Arguments:
   - summary: map with keys
       :changed-forms    [qn ...]        — qualified names of changed forms
       :sig-changes      {qn -> sig-entry} — signature diffs
       :callers-affected int               — total caller count across changed forms
       :callers-meta     [...]             — flattened caller list with file/line
       :warnings-queued? bool              — whether :carto/impact-warning events
                                             were dispatched

   Returns the agent-facing shape described in the task brief.
   Returns nil if summary is nil/empty.

   Pure function."
  [summary]
  (when (and (map? summary) (seq (:changed-forms summary)))
    (let [changed      (vec (:changed-forms summary))
          sig-changes  (into {}
                             (map (fn [[qn entry]]
                                    [qn (normalize-sig entry)]))
                             (or (:sig-changes summary) {}))
          callers-meta (or (:callers-meta summary) [])
          risky        (callers->risky callers-meta)]
      (cond-> {:changed-forms    changed
               :callers-affected (or (:callers-affected summary) (count callers-meta))
               :warnings-queued? (boolean (:warnings-queued? summary))}
        (seq sig-changes) (assoc :sig-changes sig-changes)
        (seq risky)       (assoc :risky-callers risky)))))

;; =============================================================================
;; EDN rendering for MCP text content
;; =============================================================================

(defn render-read-section
  "Render a :carto read-outline map as a short human-readable text block
   suitable for appending to an MCP text-content response.

   Keeps the full EDN form so programmatic consumers can re-read it."
  [carto]
  (when carto
    (str "\n=== Carto ===\n" (pr-str carto))))

(defn render-write-section
  "Render a :carto-impact map as a text block for MCP file_write responses."
  [impact]
  (when impact
    (str "\n=== Carto Impact ===\n" (pr-str impact))))

(def ^:private EnrichedForm
  [:map [:qn {:optional true} [:maybe :string]]
   [:id {:optional true} [:maybe :string]]
   [:callers {:optional true} [:maybe [:sequential :any]]]
   [:callees {:optional true} [:maybe [:sequential :any]]]
   [:implements {:optional true} [:maybe [:sequential :any]]]
   [:staleness-score {:optional true} :any]
   [:last-grounded {:optional true} [:maybe [:or :int inst?]]]
   [:line {:optional true} :any]
   [:type {:optional true} :any]
   [:vis {:optional true} :any]])

(def ^:private ReadOutline
  [:map [:mode :keyword]
   [:outline [:vector [:map [:qn [:maybe :string]] [:callers :int] [:callees :int]
                       [:implements :int] [:staleness :double]]]]
   [:stale? :boolean]
   [:form-count :int]
   [:hints {:optional true}
    [:map [:top-risky {:optional true} [:vector [:map [:qn [:maybe :string]] [:callers :int]]]]
     [:recently-edited {:optional true} [:vector [:map [:qn [:maybe :string]] [:seconds-ago :int]]]]]]
   [:truncated? {:optional true} [:= true]]])

(def ^:private Enrichment
  [:maybe [:map [:forms {:optional true} [:maybe [:sequential EnrichedForm]]]
           [:mode {:optional true} [:maybe :keyword]]
           [:stale? {:optional true} :any]
           [:form-count {:optional true} [:maybe :int]]
           [:truncated? {:optional true} :any]]])

(m/=> read-outline
      [:function
       [:=> [:cat Enrichment] [:maybe ReadOutline]]
       [:=> [:cat Enrichment [:maybe [:map [:now-ms {:optional true} :int]
                                     [:recent-window-ms {:optional true} :int]
                                     [:max-risky {:optional true} :int]
                                     [:max-recent {:optional true} :int]]]]
        [:maybe ReadOutline]]])

(m/=> write-impact
      [:=> [:cat [:maybe [:map [:changed-forms {:optional true} [:maybe [:sequential :string]]]
                          [:sig-changes {:optional true}
                           [:maybe [:map-of :string [:map [:old {:optional true} [:maybe [:map [:arities {:optional true} [:maybe [:sequential :int]]]]]]
                                                     [:new {:optional true} [:maybe [:map [:arities {:optional true} [:maybe [:sequential :int]]]]]]]]]]
                          [:callers-affected {:optional true} [:maybe :int]]
                          [:callers-meta {:optional true}
                           [:maybe [:sequential [:map [:qn {:optional true} [:maybe :string]]
                                                 [:file {:optional true} [:maybe :string]]
                                                 [:line {:optional true} [:maybe :int]]]]]]
                          [:warnings-queued? {:optional true} :any]]]]
       [:maybe [:map [:changed-forms [:vector :string]]
                [:callers-affected :int]
                [:warnings-queued? :boolean]
                [:sig-changes {:optional true} [:map-of :string :map]]
                [:risky-callers {:optional true} [:vector [:map [:qn :any]]]]]]])

(m/=> render-read-section [:=> [:cat [:maybe :map]] [:maybe :string]])

(m/=> render-write-section [:=> [:cat [:maybe :map]] [:maybe :string]])
