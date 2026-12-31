;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.catchup.grounding
  "Grounding freshness checks for catchup enrichment.

   Responsibility: Determine which memory entries need re-grounding
   (i.e., their source files have changed or were never read).

   Pure functions for age computation and warning generation.
   Boundary function for Chroma queries with timeout.

   Extracted from catchup.enrichment (SRP split)."
  (:require [hive-knowledge.catchup.resolve :as resolve]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-dsl.result :refer [rescue]]
            [malli.core :as m]))

;; =============================================================================
;; Age Computation (pure)
;; =============================================================================

(defn entry-grounding-age-days
  "Compute age in days since entry was last grounded.
   Returns nil if never grounded or unparseable."
  [entry]
  (let [grounded-at (or (get-in entry [:metadata :grounded-at])
                        (:grounded-at entry))]
    (when (and grounded-at (not (str/blank? (str grounded-at))))
      (rescue nil
        (let [grounded-inst (cond
                                      (instance? java.util.Date grounded-at)
                                      (.toInstant grounded-at)
      
                                      (string? grounded-at)
                                      (java.time.Instant/parse grounded-at)
      
                                      :else nil)]
                  (when grounded-inst
                    (.toDays (java.time.Duration/between grounded-inst (java.time.Instant/now)))))))))

;; =============================================================================
;; Groundability (pure)
;; =============================================================================

(defn entry-source-ref
  "The entry's source anchor (a file path), or nil if it has none.
   Tolerates both backend shapes: Chroma flattens :source-file to a top-level
   key, the legacy shape nests it under :metadata."
  [entry]
  (let [sf (or (get-in entry [:metadata :source-file])
               (:source-file entry))]
    (when-not (str/blank? (str sf))
      (str sf))))

(defn entry-groundable?
  "Can the grounding writer ever ground this entry?

   Grounding verifies an entry against a source file it cites. An entry with no
   source anchor (a prose decision, say) has nothing to verify against, so no
   re-grounding run can ever stamp it. Reporting such an entry as 'stale' is
   reporting work that no code path can perform."
  [entry]
  (some? (entry-source-ref entry)))

;; =============================================================================
;; Warning Generation (pure)
;; =============================================================================

(defn entry->grounding-warning
  "Return a warning map if entry needs regrounding, nil otherwise.
   Ungroundable entries never warn — see `entry-groundable?`."
  [entry max-age-days]
  (let [entry-id (or (:id entry) "unknown")
        entry-type (name (or (:type entry) "unknown"))
        grounded-at (or (get-in entry [:metadata :grounded-at])
                        (:grounded-at entry))
        age-days (entry-grounding-age-days entry)
        never-grounded? (or (nil? grounded-at)
                            (str/blank? (str grounded-at)))
        stale? (and (entry-groundable? entry)
                    (or never-grounded?
                        (and age-days (> age-days max-age-days))))]
    (when stale?
      {:id entry-id
       :type entry-type
       :grounded-at (when-not never-grounded? (str grounded-at))
       :age-days age-days
       :never-grounded? never-grounded?
       :preview (subs (str (:content entry ""))
                      0 (min (count (str (:content entry ""))) 60))})))

;; =============================================================================
;; Freshness Check (boundary — Chroma query + timeout)
;; =============================================================================

(defn check-grounding-freshness
  "Check grounding freshness of top project entries.
   Queries the memory facade for decisions + conventions and checks
   each for staleness. Backend-agnostic via hive-mcp.vectordb.facade —
   routed to Chroma, Milvus, or Qdrant per the :default slot."
  [project-id & [{:keys [max-age-days limit timeout-ms]
                  :or {max-age-days 7 limit 20 timeout-ms 5000}}]]
  (let [query-entries (resolve/resolve! 'hive-mcp.vectordb.facade/query-entries)
        result-future
        (future
          (try
            (let [decisions (query-entries :type "decision"
                                           :project-id project-id
                                           :limit limit)
                  conventions (query-entries :type "convention"
                                             :project-id project-id
                                             :limit limit)
                  all-entries (take (* 2 limit) (concat decisions conventions))
                  ;; Only groundable entries are in scope: staleness is undefined
                  ;; for an entry the writer can never ground. Counting them as
                  ;; "checked" (and therefore stale) reports every prose memory
                  ;; as a problem forever.
                  {groundable true ungroundable false} (group-by entry-groundable? all-entries)
                  warnings (->> groundable
                                (keep #(entry->grounding-warning % max-age-days))
                                (vec))]
              {:total-checked (count groundable)
               :stale-count (count warnings)
               :stale-entries warnings
               :ungroundable-count (count ungroundable)
               :timed-out? false})
            (catch Exception e
              (log/debug "Grounding freshness check failed:" (.getMessage e))
              {:total-checked 0
               :stale-count 0
               :stale-entries []
               :ungroundable-count 0
               :error (.getMessage e)
               :timed-out? false})))
        result (deref result-future timeout-ms ::timeout)]
    (if (= result ::timeout)
      (do
        (future-cancel result-future)
        (log/warn "Grounding freshness check timed out after" timeout-ms "ms")
        {:total-checked 0
         :stale-count 0
         :stale-entries []
         :ungroundable-count 0
         :timed-out? true})
      result)))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private GroundedAt
  [:any {:gen/schema [:maybe [:enum "2026-01-01T00:00:00Z" "2099-01-01T00:00:00Z" "" "garbage"]]}])

(def Entry
  "A memory entry as grounding reads it. Both backend shapes: top-level
   :grounded-at / :source-file (Chroma) or nested under :metadata (legacy)."
  [:map
   [:id {:optional true} [:maybe :string]]
   [:type {:optional true} [:maybe [:or :keyword :string]]]
   [:content {:optional true} :any]
   [:grounded-at {:optional true} GroundedAt]
   [:source-file {:optional true} [:any {:gen/schema [:maybe [:enum "src/a.clj" ""]]}]]
   [:metadata {:optional true}
    [:maybe [:map
             [:grounded-at {:optional true} GroundedAt]
             [:source-file {:optional true} [:any {:gen/schema [:maybe [:enum "src/b.clj" ""]]}]]]]]])

(def GroundingWarning
  "One stale-entry warning."
  [:map
   [:id :any]
   [:type :string]
   [:grounded-at [:maybe :string]]
   [:age-days [:maybe :int]]
   [:never-grounded? :boolean]
   [:preview :string]])

(def FreshnessReport
  "What `check-grounding-freshness` returns."
  [:map
   [:total-checked nat-int?]
   [:stale-count nat-int?]
   [:stale-entries [:vector GroundingWarning]]
   [:ungroundable-count nat-int?]
   [:timed-out? :boolean]
   [:error {:optional true} [:maybe :string]]])

(m/=> entry-grounding-age-days [:=> [:cat Entry] [:maybe :int]])
(m/=> entry-source-ref [:=> [:cat Entry] [:maybe :string]])
(m/=> entry-groundable? [:=> [:cat Entry] :boolean])
(m/=> entry->grounding-warning [:=> [:cat Entry nat-int?] [:maybe GroundingWarning]])
(m/=> check-grounding-freshness
      [:=> [:cat [:maybe :string]
            [:? [:maybe [:map
                         [:max-age-days {:optional true} nat-int?]
                         [:limit {:optional true} pos-int?]
                         [:timeout-ms {:optional true} pos-int?]]]]]
       FreshnessReport])
