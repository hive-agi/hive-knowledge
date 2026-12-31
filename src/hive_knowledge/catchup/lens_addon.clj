;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.catchup.lens-addon
  "Addon glue — registers a catchup relevance lens provider with hive-mcp's
   `:catchup/lens` extension at addon-init time.

   hive-mcp.tools.catchup looks up `:catchup/lens` (an optional
   `(fn [filtered-axioms relevance-ctx] -> axioms)`) at its relevance seam and
   applies it ONLY if present. Without this hook hive-mcp emits today's
   relevance output verbatim — a clean degraded mode (FOSS / knowledge-less
   deployments). DIP: hive-mcp doesn't know the extension key OR the provider
   exists; it just applies whatever ifn the registry hands it.

   PROVIDER BEHAVIOR — `lens-provider`:
     1. `lens-rerank` — a LOSSLESS re-rank of the relevance-filtered axioms
        (same set, reordered): atlas-pointer + active-vocabulary axioms first.
     2. Tier-1 ATLAS PUSH — prepend cross-scope atlas pointer notes
        (`atlas-entries`) so the navigation index pierces FIRST via the
        ---MEMORY--- stream. \"Push the index, pull the depth.\"
   The result is a SUPERSET of the input axioms (atlas pins added, nothing
   dropped); with no store it degrades to the plain lossless re-rank. Richer
   behavior (kanban inprogress harvest, persona compose) can extend the same
   seam without touching core."
  (:require [clojure.set :as set]
            [hive-knowledge.host.ext :as ext]
            [hive-knowledge.host.catchup :as hier]
            [hive-knowledge.host.catchup :as rel]
            [hive-knowledge.catchup.lens :as lens]
            [taoensso.timbre :as log]
            [hive-spi.memory.ports :as ports]
            [hive-spi.memory.registry :as mp]
            [malli.core :as m]
            [hive-knowledge.memory.read-answer :as read-answer]))

(defn- overlap
  "Count of topic-tags shared between `entry` and the active vocabulary set."
  [entry relevant]
  (count (set/intersection (rel/topic-tags (:tags entry)) relevant)))

(defn lens-rerank
  "Pure, LOSSLESS re-rank of relevance-filtered axioms by a 3-key sort:
     (1) atlas-tagged pointer notes (per the lens's :atlas-tags) first;
     (2) then by persona-priority hits — RAW-tag matches against the lens's
         :priority-tags (raw, so they survive relevance's vocabulary
         noise-stripping — e.g. \"carto\" is stripped by topic-tags);
     (3) then by vocabulary overlap (noise-stripped entry tags ∩ ctx
         :project-keywords ∪ :vocabulary).
   Stable — equal-key entries keep incoming order. Same set in, same set out.
   The 2-arity uses `identity-lens` (no persona boost)."
  ([axioms relevance-ctx]
   (lens-rerank axioms relevance-ctx lens/identity-lens))
  ([axioms relevance-ctx lens]
   (let [vocab      (set/union (or (:project-keywords relevance-ctx) #{})
                               (or (:vocabulary relevance-ctx) #{}))
         priority   (lens/priority-tags lens)               ;; persona boost — raw-tag match
         atlas-tags (lens/atlas-tags lens)
         rank       (fn [e]
                      (let [raw (set (map str (or (:tags e) [])))]
                        [(if (some atlas-tags raw) 0 1)              ;; atlas pins first
                         (- (count (set/intersection raw priority))) ;; then persona-priority hits
                         (- (overlap e vocab))]))]                   ;; then vocabulary overlap
     (vec (sort-by rank axioms)))))

;; =============================================================================
;; Tier-1 ATLAS PUSH — surface cross-scope hyperreference pointer notes first
;; =============================================================================

(def ^:private atlas-tag-priority
  "Pin order within the atlas block — lower pierces earlier. Master navigation
   indexes (topic-pointer / pointer-of-pointers) before foundation-lib pointers."
  {"topic-pointer" 0 "pointer-of-pointers" 1 "library-pointer" 2})

(defn- atlas-rank
  "Rank by strongest (lowest) atlas-tag priority; 3 if none match."
  [entry]
  (->> (:tags entry) (map str) (keep atlas-tag-priority) (reduce min 3)))

(defn- atlas-in-scope?
  "A Tier-1 atlas note belongs in THIS project's catchup iff it is global or
   within the project hierarchy (self + descendants). Siblings are excluded —
   HCR is strictly top-down. NB: this filter cannot be deferred to the
   downstream piggyback scope-filter, because atlas notes carry
   `catchup-priority`, which bypasses scope there (so a sibling would leak)."
  [entry hierarchy-ids]
  (let [tags (into #{} (map str) (:tags entry))]
    (or (= "global" (:project-id entry))
        (contains? tags "scope:global")
        (contains? hierarchy-ids (:project-id entry)))))

(defn atlas-entries
  "Cross-scope fetch of Tier-1 atlas pointer notes for `project-id`, ranked
   master-index-first and capped at the lens's :atlas budget. Returns FULL
   entries (content included — these ride the ---MEMORY--- pierce as the
   session's navigation index). IO + rescue-wrapped: never throws; returns []
   on any failure or when no store is configured. A tag whose store read
   failed (an error map, not entries) contributes no entries."
  [project-id lens]
  (try
    (if-not (mp/store-set?)
      []
      (let [store         (mp/get-store)
            cap           (lens/cap lens :atlas)
            hierarchy-ids (set (hier/compute-hierarchy-project-ids project-id))]
        (->> (lens/atlas-tags lens)
             (mapcat (fn [t] (read-answer/entries [:catchup/atlas t]
                                                  (ports/query-entries store {:tags [t] :limit cap}))))
             (reduce (fn [m e] (assoc m (:id e) e)) {})   ;; de-dup by :id
             vals
             (filter #(atlas-in-scope? % hierarchy-ids))
             (sort-by atlas-rank)
             (take cap)
             vec)))
    (catch Throwable t
      (log/warn t "catchup-lens: atlas fetch failed; skipping atlas push")
      [])))

(defn inject-atlas
  "Pure: prepend `atlas-notes` (Tier-1 pins) ahead of the re-ranked `axioms`,
   de-duped by :id (an atlas note already present as an axiom is not doubled).
   Superset of `axioms` — never drops an entry. Atlas pierces first."
  [axioms atlas-notes]
  (let [seen (into #{} (map :id) axioms)]
    (into (vec (remove #(seen (:id %)) atlas-notes)) (vec axioms))))

;; =============================================================================
;; Kanban signal — what the project is ACTIVELY working on right now
;; =============================================================================

(def ^:private inprogress-status-tags
  "Every spelling the STATUS slot of an in-progress kanban row may carry.
   `doing` is canonical; `inprogress` survives on older entries."
  ["doing" "inprogress"])

(def ^:private inprogress-cap
  "Max in-progress rows harvested per status spelling."
  20)

(defn inprogress-tags
  "Tag collections of the kanban rows currently in progress within
   `project-id`'s hierarchy — the input `lens/from-inprogress-tags` folds into
   a domain vocabulary. IO + rescue-wrapped: never throws; returns [] on any
   failure or when no store is configured. A status whose store read failed
   (an error map, not entries) contributes no rows."
  [project-id]
  (try
    (if-not (mp/store-set?)
      []
      (let [store (mp/get-store)
            hierarchy-ids (set (hier/compute-hierarchy-project-ids project-id))
            in-scope? (if (seq hierarchy-ids)
                        #(contains? hierarchy-ids (:project-id %))
                        (constantly true))]
        (->> inprogress-status-tags
             (mapcat (fn [t] (read-answer/entries [:catchup/inprogress t]
                                                  (ports/query-entries store {:tags ["kanban" t]
                                                                              :limit inprogress-cap}))))
             (reduce (fn [m e] (assoc m (:id e) e)) {})   ;; de-dup by :id
             vals
             (filter in-scope?)
             (mapv :tags))))
    (catch Throwable t
      (log/warn t "catchup-lens: kanban inprogress harvest failed; skipping")
      [])))

(defn lens-provider
  "Registered `:catchup/lens` provider. Four moves:
     1. KANBAN DEFAULT — harvest the in-progress rows' tags for this project
        and fold them into a default lens (`lens/from-inprogress-tags`). No
        active work, or no store, yields `identity-lens`.
     2. PERSONA COMPOSE — coerce the opaque `:persona-lens` carried in
        `relevance-ctx` (plain EDN, supplied by a persona via the hive-mcp args
        boundary; nil/absent => identity) and compose it OVER the kanban
        default (`lens/compose`, persona wins). DIP: this ns never depends on
        hive-agent; the persona lens is opaque data coerced by
        `hive-knowledge.catchup.lens`.
     3. LOSSLESS re-rank of the relevance-filtered axioms under that lens
        (`lens-rerank` — :priority-tags boost, lens :atlas-tags pin).
     4. Tier-1 ATLAS PUSH — prepend cross-scope atlas pointer notes (per the
        composed lens's :atlas-tags / :atlas cap) so the navigation index
        pierces first via the ---MEMORY--- stream.
   Result is a SUPERSET of the input axioms (atlas pins added, nothing dropped).
   With no persona, no active work and no store it is byte-for-byte the plain
   lossless re-rank."
  [axioms relevance-ctx]
  (let [kanban   (lens/from-inprogress-tags (inprogress-tags (:project-id relevance-ctx)))
        lens     (lens/compose kanban (:persona-lens relevance-ctx))
        reranked (lens-rerank axioms relevance-ctx lens)
        atlas    (atlas-entries (:project-id relevance-ctx) lens)]
    (inject-atlas reranked atlas)))

(defn install!
  "Register `lens-provider` under `:catchup/lens`. Idempotent / REPL-safe
   (last-write-wins on a single ifn). Returns the provider fn."
  []
  (ext/register! :catchup/lens lens-provider)
  (log/info "catchup-lens: registered :catchup/lens provider (lossless re-rank + Tier-1 atlas push)")
  lens-provider)

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private Tag
  [:string {:gen/elements ["clojure" "fp" "carto" "topic-pointer" "library-pointer" "misc"]}])

(def Entry
  "A memory entry as the lens reads it: an :id and its :tags. Open map."
  [:map
   [:id {:optional true} [:string {:gen/elements ["a" "b" "c" "d"]}]]
   [:tags {:optional true} [:maybe [:sequential {:gen/max 3} Tag]]]
   [:project-id {:optional true} [:maybe :string]]])

(def RelevanceCtx
  "The relevance ctx hive-mcp hands the `:catchup/lens` provider."
  [:map
   [:project-id {:optional true} [:maybe :string]]
   [:project-keywords {:optional true} [:maybe [:set {:gen/max 3} Tag]]]
   [:vocabulary {:optional true} [:maybe [:set {:gen/max 3} Tag]]]
   [:persona-lens {:optional true} [:maybe lens/LensFields]]])

(def ^:private Entries [:sequential {:gen/max 5} Entry])

(m/=> lens-rerank
      [:function
       [:=> [:cat Entries RelevanceCtx] [:vector Entry]]
       [:=> [:cat Entries RelevanceCtx lens/Lens] [:vector Entry]]])
(m/=> atlas-entries [:=> [:cat [:maybe :string] lens/Lens] [:vector Entry]])
(m/=> inject-atlas [:=> [:cat Entries Entries] [:vector Entry]])
(m/=> inprogress-tags [:=> [:cat [:maybe :string]] [:vector [:maybe [:sequential :any]]]])
(m/=> lens-provider [:=> [:cat Entries RelevanceCtx] [:vector Entry]])
(m/=> install! [:=> [:cat] fn?])
