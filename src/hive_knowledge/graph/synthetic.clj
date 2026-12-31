;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.synthetic
  "CRUD operations for Synthetic (Emergent) Knowledge Nodes.

   Synthetic nodes represent emergent patterns discovered through co-access
   analysis, temporal proximity, or semantic similarity. They project onto
   entries via :projects-to edges, enabling pattern-level queries.

   Per an earlier design decision: Emergent knowledge is, not stored as
   raw entries, but as synthesized clusters."
  (:require [hive-knowledge.host.kg :as conn]
            [hive-knowledge.host.kg :as schema]
            [taoensso.timbre :as log]
            [malli.core :as m]))

;; =============================================================================
;; Synthetic Types & Schema (owned by hive-knowledge, injected into KG via IAddon)
;; =============================================================================

(def synthetic-types
  "Valid types for synthetic (emergent) knowledge nodes.

   - :co-access          - Entries frequently recalled together
   - :temporal-proximity - Entries created/accessed within time windows
   - :semantic-cluster   - Entries with high embedding similarity
   - :workflow-step      - Sequential pattern in agent workflows
   - :decision-cluster   - Related decisions forming a decision tree"
  #{:co-access :temporal-proximity :semantic-cluster
    :workflow-step :decision-cluster})

(def synthetic-schema
  "DataScript schema for synthetic emergent nodes.

   Synthetic nodes are discovered patterns that don't exist as direct
   memory entries. They aggregate multiple entries via :projects-to
   edges, enabling pattern-level queries without denormalizing content."
  {:kg-synthetic/id             {:db/unique :db.unique/identity
                                 :db/doc "Unique synthetic node ID (UUID string)"}
   :kg-synthetic/type           {:db/doc "Synthetic type from synthetic-types set"}
   :kg-synthetic/members        {:db/cardinality :db.cardinality/many
                                 :db/doc "Set of member entry IDs that form this cluster"}
   :kg-synthetic/confidence     {:db/doc "Aggregate confidence score 0.0-1.0"}
   :kg-synthetic/created-at     {:db/doc "Timestamp when pattern was first discovered (inst)"}
   :kg-synthetic/last-reinforced {:db/doc "Timestamp when pattern was last reinforced by co-access (inst)"}
   :kg-synthetic/centroid       {:db/doc "Optional embedding vector representing cluster centroid"}
   :kg-synthetic/label          {:db/doc "Human-readable label for the synthetic node"}
   :kg-synthetic/scope          {:db/doc "Project scope where this pattern was discovered"}
   :kg-synthetic/conductance    {:db/doc "Conductance phi in [0,1] of member-set partition. Lower=tighter cluster. Backfilled by graph.synthetic-quality. Catchup filter (GAV2-X.3) drops synthetics above threshold."}
   :kg-synthetic/distill-status {:db/doc "Distill stage verdict (plan KG-LIFECYCLE): :created or :refused. Absent = never asked. hive-knowledge.distill never asks a synthetic twice once this is set."}
   :kg-synthetic/distill-reason {:db/doc "Why the distill stage refused this synthetic (the crystallizer's reason)."}
   :kg-synthetic/distill-entry  {:db/doc "Id of the emerged memory entry the distill stage wrote for this synthetic."}
   :kg-synthetic/distill-at     {:db/doc "When the distill stage recorded its verdict (inst)."}})

(defn valid-synthetic-type?
  "Check if a synthetic type is valid."
  [synthetic-type]
  (contains? synthetic-types synthetic-type))

(m/=> valid-synthetic-type? [:=> [:cat :any] :boolean])

(defn register-schema!
  "Register synthetic KG schema and relation types into the hive-mcp extension registry.
   Must be called before the KG store is first accessed (addon init time)."
  []
  (schema/register-kg-schema! synthetic-schema)
  (schema/register-relation-type! :projects-to))

(m/=> register-schema! [:=> [:cat] :any])

;; =============================================================================
;; ID Generation
;; =============================================================================

(defn generate-synthetic-id
  "Generate a unique synthetic node ID with timestamp prefix.
   Format: synth-yyyyMMddTHHmmss-XXXXXX"
  []
  (let [now (java.time.LocalDateTime/now)
        formatter (java.time.format.DateTimeFormatter/ofPattern "yyyyMMdd'T'HHmmss")
        timestamp (.format now formatter)
        random-hex (format "%06x" (rand-int 0xFFFFFF))]
    (str "synth-" timestamp "-" random-hex)))

(m/=> generate-synthetic-id [:=> [:cat] :string])

;; =============================================================================
;; Create Operations
;; =============================================================================

(defn create-synthetic!
  "Create a new synthetic (emergent) node.

   Required keys:
   - :type       - Synthetic type (must be in synthetic-types)
   - :members    - Initial set of member entry IDs (at least 2)

   Optional keys:
   - :id           - Custom ID (auto-generated if not provided)
   - :confidence   - Aggregate confidence score 0.0-1.0 (default: 0.5)
   - :label        - Human-readable label
   - :scope        - Project scope where discovered
   - :centroid     - Optional embedding vector

   Returns the synthetic node ID on success, throws on validation failure."
  [{:keys [id type members confidence label scope centroid]
    :or {confidence 0.5}}]
  ;; Validate type
  (when-not (valid-synthetic-type? type)
    (throw (ex-info "Invalid synthetic type"
                    {:type type
                     :valid-types synthetic-types})))
  ;; Validate members
  (when (or (nil? members) (< (count members) 2))
    (throw (ex-info "Synthetic node requires at least 2 members"
                    {:members members})))
  ;; Validate confidence
  (when-not (schema/valid-confidence? confidence)
    (throw (ex-info "Invalid confidence score (must be 0.0-1.0)"
                    {:confidence confidence})))

  (let [synth-id (or id (generate-synthetic-id))
        now (java.util.Date.)
        synth-data (cond-> {:db/id "synth-temp"
                            :kg-synthetic/id synth-id
                            :kg-synthetic/type type
                            :kg-synthetic/confidence confidence
                            :kg-synthetic/created-at now
                            :kg-synthetic/last-reinforced now}
                     label (assoc :kg-synthetic/label label)
                     scope (assoc :kg-synthetic/scope scope)
                     centroid (assoc :kg-synthetic/centroid centroid))
        member-txs (mapv (fn [mid] [:db/add "synth-temp" :kg-synthetic/members mid])
                         members)]
    (conn/transact! (into [synth-data] member-txs))
    synth-id))

;; =============================================================================
;; Read Operations
;; =============================================================================

(defn get-synthetic
  "Get a synthetic node by its ID.
   Returns the synthetic entity map or nil if not found."
  [synth-id]
  (when-let [eid (conn/entid [:kg-synthetic/id synth-id])]
    (conn/pull-entity '[*] eid)))

(m/=> get-synthetic [:=> [:cat :string] [:maybe :map]])

(defn get-synthetics-by-type
  "Query all synthetic nodes of a specific type.
   Optional scope filter."
  ([synth-type]
   (get-synthetics-by-type synth-type nil))
  ([synth-type scope]
   (let [base-query '[:find [(pull ?e [*]) ...]
                      :in $ ?type
                      :where [?e :kg-synthetic/type ?type]]
         scoped-query '[:find [(pull ?e [*]) ...]
                        :in $ ?type ?scope
                        :where
                        [?e :kg-synthetic/type ?type]
                        [?e :kg-synthetic/scope ?scope]]]
     (if scope
       (conn/query scoped-query synth-type scope)
       (conn/query base-query synth-type)))))

(m/=> get-synthetics-by-type [:function
                                 [:=> [:cat :keyword] [:sequential :map]]
                                 [:=> [:cat :keyword [:maybe :string]] [:sequential :map]]])

(defn get-all-synthetics
  "Get all synthetic nodes. Use with caution on large graphs.
   Optional scope filter."
  ([]
   (get-all-synthetics nil))
  ([scope]
   (let [base-query '[:find [(pull ?e [*]) ...]
                      :where [?e :kg-synthetic/id]]
         scoped-query '[:find [(pull ?e [*]) ...]
                        :in $ ?scope
                        :where
                        [?e :kg-synthetic/id]
                        [?e :kg-synthetic/scope ?scope]]]
     (if scope
       (conn/query scoped-query scope)
       (conn/query base-query)))))

(m/=> get-all-synthetics [:function
                             [:=> [:cat] [:sequential :map]]
                             [:=> [:cat [:maybe :string]] [:sequential :map]]])

(defn get-synthetics-for-member
  "Get all synthetic nodes that contain the given member ID.
   Returns vector of synthetic entities."
  [member-id]
  (let [query '[:find [(pull ?e [*]) ...]
                :in $ ?member
                :where [?e :kg-synthetic/members ?member]]]
    (conn/query query member-id)))

(m/=> get-synthetics-for-member [:=> [:cat :string] [:sequential :map]])

;; =============================================================================
;; Update Operations
;; =============================================================================

(defn update-synthetic-confidence!
  "Update the confidence score of a synthetic node.
   Returns true on success, nil if node not found.
   Throws on validation failure."
  [synth-id new-confidence]
  (when-not (schema/valid-confidence? new-confidence)
    (throw (ex-info "Invalid confidence score (must be 0.0-1.0)"
                    {:confidence new-confidence})))
  (when-let [eid (conn/entid [:kg-synthetic/id synth-id])]
    (conn/transact! [[:db/add eid :kg-synthetic/confidence new-confidence]])
    true))

(m/=> update-synthetic-confidence! [:=> [:cat :string :double] [:maybe :boolean]])

(defn reinforce-synthetic!
  "Update the last-reinforced timestamp of a synthetic node.
   Call when a synthetic pattern is re-observed (e.g., co-access).
   Returns true on success, nil if node not found."
  [synth-id]
  (when-let [eid (conn/entid [:kg-synthetic/id synth-id])]
    (conn/transact! [[:db/add eid :kg-synthetic/last-reinforced (java.util.Date.)]])
    true))

(m/=> reinforce-synthetic! [:=> [:cat :string] [:maybe :boolean]])

(defn increment-synthetic-confidence!
  "Increment the confidence score of a synthetic node by delta.
   Clamps result to 0.0-1.0 range.
   Returns the new confidence score, or nil if node not found."
  [synth-id delta]
  (when-let [synth (get-synthetic synth-id)]
    (let [old-confidence (or (:kg-synthetic/confidence synth) 0.5)
          new-confidence (-> (+ old-confidence delta)
                             (max 0.0)
                             (min 1.0))]
      (update-synthetic-confidence! synth-id new-confidence)
      new-confidence)))

(m/=> increment-synthetic-confidence! [:=> [:cat :string :double] [:maybe :double]])

;; =============================================================================
;; Member Operations
;; =============================================================================

(defn add-member!
  "Add a member entry ID to a synthetic node's cluster.
   Returns true on success, nil if node not found."
  [synth-id member-id]
  (when-let [eid (conn/entid [:kg-synthetic/id synth-id])]
    (conn/transact! [[:db/add eid :kg-synthetic/members member-id]])
    true))

(m/=> add-member! [:=> [:cat :string :string] [:maybe :boolean]])

(defn remove-member!
  "Remove a member entry ID from a synthetic node's cluster.
   Returns true on success, nil if node not found.

   Note: Does not delete the synthetic node even if members drop below 2.
   The caller should handle cleanup if needed."
  [synth-id member-id]
  (when-let [eid (conn/entid [:kg-synthetic/id synth-id])]
    (conn/transact! [[:db/retract eid :kg-synthetic/members member-id]])
    true))

(m/=> remove-member! [:=> [:cat :string :string] [:maybe :boolean]])

(defn get-members
  "Get all member IDs of a synthetic node.
   Returns a set of member IDs, or nil if node not found."
  [synth-id]
  (when-let [synth (get-synthetic synth-id)]
    (set (:kg-synthetic/members synth))))

(m/=> get-members [:=> [:cat :string] [:maybe [:set :any]]])

;; =============================================================================
;; Projection Edge Operations
;; =============================================================================
;;
;; Projection edges connect synthetic nodes to their constituent entries.
;; These are stored as regular KG edges with relation :projects-to.

(defn add-projection-edge!
  "Create a projection edge from a synthetic node to an entry.
   The edge represents that the synthetic pattern 'projects to' the entry.

   Arguments:
   - synth-id  - The synthetic node ID
   - entry-id  - The memory entry ID

   Optional keys:
   - :confidence - Edge confidence (default: matches synthetic confidence)
   - :scope      - Edge scope (defaults to synthetic's scope)

   Returns the edge ID on success."
  [synth-id entry-id & [{:keys [confidence scope]}]]
  (let [synth (get-synthetic synth-id)
        edge-id (conn/gen-edge-id)
        now (java.util.Date.)
        synth-confidence (or (:kg-synthetic/confidence synth) 0.5)
        synth-scope (:kg-synthetic/scope synth)
        edge-data (cond-> {:kg-edge/id edge-id
                           :kg-edge/from synth-id
                           :kg-edge/to entry-id
                           :kg-edge/relation :projects-to
                           :kg-edge/confidence (or confidence synth-confidence)
                           :kg-edge/created-at now
                           :kg-edge/last-verified now
                           :kg-edge/source-type :inferred}
                    (or scope synth-scope) (assoc :kg-edge/scope (or scope synth-scope)))]
    (conn/transact! [edge-data])
    edge-id))

(declare get-projections)

(def default-max-projections
  "Most :projects-to edges one synthetic may carry before
   add-projection-edges-batch! stops writing new ones [NATIVE-RSS-0.4].
   Matches `default-blob-threshold`: a synthetic past it is already a
   grab-bag blob that GC classes stale, so edges beyond it are pure datom
   cost. Bounds the derived projection layer per synthetic (measured
   2026-08-30: orphaned synthetics averaged 174 edges, the largest 2,667)."
  15)

(defn under-projection-cap?
  "True when a synthetic carrying `projection-count` :projects-to edges may
   take one more under `max-projections`. Pure predicate — no side effects."
  [projection-count max-projections]
  (< projection-count max-projections))

(m/=> under-projection-cap? [:=> [:cat nat-int? nat-int?] :boolean])

(defn add-projection-edges-batch!
  "Batch-create projection edges from a synthetic node to multiple entries.
   Single transaction instead of N separate ones.

   Capped per synthetic [NATIVE-RSS-0.4]: a target the synthetic already
   projects to is not written again, and no new edge is written once the
   synthetic carries :max-projections of them (default
   `default-max-projections`). Existing projections count toward the cap,
   read in ONE query before the write.

   Optional keys: :confidence, :scope, :max-projections.

   Returns vector of edge IDs actually written (empty when capped)."
  [synth-id entry-ids & [{:keys [confidence scope max-projections]
                          :or {max-projections default-max-projections}}]]
  (let [synth (get-synthetic synth-id)
        now (java.util.Date.)
        synth-confidence (or (:kg-synthetic/confidence synth) 0.5)
        synth-scope (:kg-synthetic/scope synth)
        eff-scope (or scope synth-scope)
        existing (set (get-projections synth-id))
        targets (:admitted
                 (reduce (fn [{:keys [seen admitted] :as acc} entry-id]
                           (cond
                             (contains? seen entry-id) acc
                             (under-projection-cap? (count seen) max-projections)
                             {:seen (conj seen entry-id) :admitted (conj admitted entry-id)}
                             :else (reduced acc)))
                         {:seen existing :admitted []}
                         entry-ids))
        edges (mapv (fn [entry-id]
                      (let [edge-id (conn/gen-edge-id)]
                        {:edge-id edge-id
                         :tx-data (cond-> {:kg-edge/id edge-id
                                           :kg-edge/from synth-id
                                           :kg-edge/to entry-id
                                           :kg-edge/relation :projects-to
                                           :kg-edge/confidence (or confidence synth-confidence)
                                           :kg-edge/created-at now
                                           :kg-edge/last-verified now
                                           :kg-edge/source-type :inferred}
                                    eff-scope (assoc :kg-edge/scope eff-scope))}))
                    targets)]
    (when (< (count targets) (count (distinct entry-ids)))
      (log/debug "add-projection-edges-batch!: capped"
                 {:synth-id synth-id :requested (count (distinct entry-ids))
                  :written (count targets) :existing (count existing)
                  :max-projections max-projections}))
    (when (seq edges)
      (conn/transact! (mapv :tx-data edges)))
    (mapv :edge-id edges)))

(defn get-projections
  "Get all entry IDs that a synthetic node projects to.
   Returns a vector of entry IDs."
  [synth-id]
  (let [query '[:find [?to ...]
                :in $ ?from
                :where
                [?e :kg-edge/from ?from]
                [?e :kg-edge/relation :projects-to]
                [?e :kg-edge/to ?to]]]
    (vec (conn/query query synth-id))))

(m/=> get-projections [:=> [:cat :string] [:vector :any]])

(defn get-projected-from
  "Get all synthetic node IDs that project to a given entry.
   Returns a vector of synthetic node IDs."
  [entry-id]
  (let [query '[:find [?from ...]
                :in $ ?to
                :where
                [?e :kg-edge/to ?to]
                [?e :kg-edge/relation :projects-to]
                [?e :kg-edge/from ?from]]]
    (vec (conn/query query entry-id))))

(m/=> get-projected-from [:=> [:cat :string] [:vector :any]])

(defn get-projection-edges
  "Get all projection edges for a synthetic node.
   Returns full edge entities with all fields."
  [synth-id]
  (let [query '[:find [(pull ?e [*]) ...]
                :in $ ?from
                :where
                [?e :kg-edge/from ?from]
                [?e :kg-edge/relation :projects-to]]]
    (conn/query query synth-id)))

(m/=> get-projection-edges [:=> [:cat :string] [:sequential :map]])

;; =============================================================================
;; Delete Operations
;; =============================================================================

(defn remove-synthetic!
  "Delete a synthetic node by its ID.
   Does NOT delete projection edges - caller should clean up separately.
   Returns true if node was removed, false if not found."
  [synth-id]
  (if-let [eid (conn/entid [:kg-synthetic/id synth-id])]
    (do
      (conn/transact! [[:db/retractEntity eid]])
      true)
    false))

(m/=> remove-synthetic! [:=> [:cat :string] :boolean])

(defn remove-synthetic-with-edges!
  "Delete a synthetic node and all its projection edges.
   Returns {:synthetic-removed? bool :edges-removed int}"
  [synth-id]
  (let [edges (get-projection-edges synth-id)
        edge-eids (keep (fn [e] (conn/entid [:kg-edge/id (:kg-edge/id e)])) edges)
        synth-eid (conn/entid [:kg-synthetic/id synth-id])
        retracts (into (mapv (fn [eid] [:db/retractEntity eid]) edge-eids)
                       (when synth-eid [[:db/retractEntity synth-eid]]))]
    (when (seq retracts)
      (conn/transact! retracts))
    {:synthetic-removed? (some? synth-eid)
     :edges-removed (count edge-eids)}))

(m/=> remove-synthetic-with-edges! [:=> [:cat :string] [:map [:synthetic-removed? :boolean] [:edges-removed :int]]])

;; =============================================================================
;; Statistics
;; =============================================================================

;; =============================================================================
;; Branch-Aware Synthetic Operations
;; =============================================================================

(defn merge-synthetic-nodes
  "Create a synthetic :workflow-step node capturing a ling's contribution
   after merging its branch.

   Called from post-merge-enrichment in yggdrasil.clj.

   Arguments:
   - :ling-id    - The ling that was merged
   - :branch     - Branch name (keyword or string)
   - :member-ids - Entry IDs from the merged diff (at least 2)
   - :scope      - Project scope
   - :label      - Optional human-readable label

   Returns the synthetic node ID on success, nil if members < 2."
  [{:keys [ling-id branch member-ids scope label]}]
  (let [branch-str (if (keyword? branch) (name branch) (str branch))
        effective-members (or member-ids
                              ;; Fallback: use ling + branch as members
                              [(str "ling:" ling-id) (str "branch:" branch-str)])
        effective-label (or label
                            (str "Merge: " branch-str " → main (by " ling-id ")"))]
    (when (>= (count effective-members) 2)
      (create-synthetic!
       {:type :workflow-step
        :members effective-members
        :confidence 0.7
        :label effective-label
        :scope (or scope (str "ling:" ling-id))}))))

(m/=> merge-synthetic-nodes [:=> [:cat :map] [:maybe :string]])

(defn synthetic-stats
  "Get statistics about synthetic nodes in the Knowledge Graph.

   Returns:
     {:total-synthetics <n>
      :by-type          {<type-kw> <count>}
      :by-scope         {<scope-string> <count>}
      :avg-members      <float>
      :avg-confidence   <float>}"
  []
  (let [all-synthetics (get-all-synthetics)
        by-type (frequencies (map :kg-synthetic/type all-synthetics))
        by-scope (frequencies (keep :kg-synthetic/scope all-synthetics))
        member-counts (map #(count (:kg-synthetic/members %)) all-synthetics)
        confidences (keep :kg-synthetic/confidence all-synthetics)]
    {:total-synthetics (count all-synthetics)
     :by-type by-type
     :by-scope by-scope
     :avg-members (if (seq member-counts)
                    (double (/ (reduce + member-counts) (count member-counts)))
                    0.0)
     :avg-confidence (if (seq confidences)
                       (double (/ (reduce + confidences) (count confidences)))
                       0.0)}))

(m/=> synthetic-stats [:=> [:cat] [:map [:total-synthetics :int] [:by-type :map] [:by-scope :map] [:avg-members :double] [:avg-confidence :double]]])

(defn- try-resolve-fn
  "Best-effort var resolution; nil on any failure. Decouples GC from resolver
   load order and keeps member-existence checks fail-open."
  [sym]
  (try (requiring-resolve sym) (catch Throwable _ nil)))

(def resolver-timeout-ms
  "Per-member resolver wall-clock budget. A stalled entry backend must not
   freeze GC; on timeout member-resolves? fails open (keeps the member)."
  3000)

(defn member-resolves?
  "True if member-id resolves to a live memory entry. Fail-open on resolver
   absence, error, OR timeout (bounded by resolver-timeout-ms): returns true so
   GC never classifies a member as dangling on uncertainty. Only a definitive
   nil (entry genuinely gone) marks it dangling."
  [member-id]
  (if-let [f (try-resolve-fn 'hive-knowledge.catchup.resolve/get-memory-entry)]
    (let [fut (future (try (some? (f member-id)) (catch Throwable _ ::error)))
          v   (deref fut resolver-timeout-ms ::timeout)]
      (when (= v ::timeout) (future-cancel fut))
      (if (boolean? v) v true))
    true))

(m/=> member-resolves? [:=> [:cat :any] :boolean])

(defn dangling-members
  "Subset of a synthetic's members that no longer resolve to live entries.
   live? defaults to member-resolves?."
  ([synth] (dangling-members synth member-resolves?))
  ([synth live?]
   (->> (:kg-synthetic/members synth)
        (remove live?)
        vec)))

(m/=> dangling-members [:function
                           [:=> [:cat :map] [:vector :any]]
                           [:=> [:cat :map ifn?] [:vector :any]]])

(def default-blob-threshold
  "Member-count strictly above which a synthetic is classed a grab-bag blob."
  15)

(defn classify-synthetic
  "Classify a synthetic for GC against blob-threshold. :stale? when it is an
   orphaned record (edges survive, node record gone), a blob, OR has any
   dangling member. Orphaned records are stale by definition, so their members
   are not resolved (:dangling is empty). live? defaults to member-resolves?."
  ([synth blob-threshold] (classify-synthetic synth blob-threshold member-resolves?))
  ([synth blob-threshold live?]
   (let [orphan?  (boolean (::orphaned-record? synth))
         mcount   (count (:kg-synthetic/members synth))
         dangling (if orphan? [] (dangling-members synth live?))
         blob?    (> mcount blob-threshold)]
     {:id               (:kg-synthetic/id synth)
      :scope            (:kg-synthetic/scope synth)
      :member-count     mcount
      :orphaned-record? orphan?
      :blob?            blob?
      :dangling         dangling
      :dangling-count   (count dangling)
      :stale?           (or orphan? blob? (boolean (seq dangling)))})))

(m/=> classify-synthetic [:function
                             [:=> [:cat :map :int] [:map [:id :any] [:scope :any] [:member-count :int] [:orphaned-record? :boolean] [:blob? :boolean] [:dangling [:vector :any]] [:dangling-count :int] [:stale? :boolean]]]
                             [:=> [:cat :map :int ifn?] [:map [:id :any] [:scope :any] [:member-count :int] [:orphaned-record? :boolean] [:blob? :boolean] [:dangling [:vector :any]] [:dangling-count :int] [:stale? :boolean]]]])

(defn- member-size-bucket [n]
  (cond (<= n 7) "3-7" (<= n 15) "8-15" (<= n 50) "16-50"
        (<= n 200) "51-200" :else "200+"))

(defn gc-report
  "Deletion-set report from selected classifications: counts by scope and a
   member-size histogram, plus a blob vs dangling-only split."
  [selected]
  {:count                 (count selected)
   :orphaned-records      (count (filter :orphaned-record? selected))
   :blobs                 (count (filter :blob? selected))
   :dangling-only         (count (filter #(and (not (:blob? %))
                                               (pos? (:dangling-count %)))
                                         selected))
   :by-scope              (frequencies (map :scope selected))
   :member-size-histogram (frequencies (map (comp member-size-bucket
                                                  :member-count)
                                            selected))})

(m/=> gc-report [:=> [:cat [:sequential :map]] [:map [:count :int] [:orphaned-records :int] [:blobs :int] [:dangling-only :int] [:by-scope :map] [:member-size-histogram :map]]])

(defn remove-member-cascade!
  "Remove a member from a synthetic AND retract the :projects-to edge to that
   member. Returns {:member-removed? bool :edges-removed int}."
  [synth-id member-id]
  (let [member-removed? (boolean (remove-member! synth-id member-id))
        edge-eids       (->> (get-projection-edges synth-id)
                             (filter #(= member-id (:kg-edge/to %)))
                             (keep #(conn/entid [:kg-edge/id (:kg-edge/id %)])))]
    (when (seq edge-eids)
      (conn/transact! (mapv (fn [eid] [:db/retractEntity eid]) edge-eids)))
    {:member-removed? member-removed?
     :edges-removed   (count edge-eids)}))

(m/=> remove-member-cascade! [:=> [:cat :string :string] [:map [:member-removed? :boolean] [:edges-removed :int]]])

;; =============================================================================
;; GC selection universe: derived from :projects-to edges, not node records
;; =============================================================================

(def synth-id-prefix
  "Id prefix every synthetic node carries (see generate-synthetic-id)."
  "synth-")

(defn projection-edge-tuples
  "Distinct [from to scope] tuples for :projects-to edges whose :kg-edge/from
   starts with synth-id-prefix. scope nil = all scopes; an edge without
   :kg-edge/scope reports scope nil and only matches the nil-scope query."
  [scope]
  (let [base   '[:find ?from ?to ?scope
                 :in $ ?prefix
                 :where
                 [?e :kg-edge/relation :projects-to]
                 [?e :kg-edge/from ?from]
                 [(clojure.string/starts-with? ?from ?prefix)]
                 [?e :kg-edge/to ?to]
                 [(get-else $ ?e :kg-edge/scope "") ?scope]]
        scoped '[:find ?from ?to ?scope
                 :in $ ?prefix ?scope
                 :where
                 [?e :kg-edge/relation :projects-to]
                 [?e :kg-edge/scope ?scope]
                 [?e :kg-edge/from ?from]
                 [(clojure.string/starts-with? ?from ?prefix)]
                 [?e :kg-edge/to ?to]]
        rows   (if scope
                 (conn/query scoped synth-id-prefix scope)
                 (conn/query base synth-id-prefix))]
    (mapv (fn [[from to sc]] [from to (when-not (= "" sc) sc)]) rows)))

(m/=> projection-edge-tuples [:=> [:cat [:maybe :string]] [:vector [:vector :any]]])

(defn count-projection-edges
  "Count of all :projects-to edges (scope nil) or those with :kg-edge/scope =
   scope, with no id-prefix filter. 0 when the store answers nothing."
  [scope]
  (or (if scope
        (conn/query '[:find (count ?e) .
                      :in $ ?scope
                      :where
                      [?e :kg-edge/relation :projects-to]
                      [?e :kg-edge/scope ?scope]]
                    scope)
        (conn/query '[:find (count ?e) .
                      :where [?e :kg-edge/relation :projects-to]]))
      0))

(m/=> count-projection-edges [:=> [:cat [:maybe :string]] :int])

(defn synthetic-record-ids
  "Set of every :kg-synthetic/id with a node record, across all scopes."
  []
  (set (conn/query '[:find [?id ...] :where [_ :kg-synthetic/id ?id]])))

(m/=> synthetic-record-ids [:=> [:cat] [:set :string]])

(defn kg-synthetic-store
  "The live-KG implementation of the synthetic GC store port, a map of fns:
   :synthetic-records   (fn [scope]) -> synthetic entity maps
   :record-ids          (fn [])      -> set of ids that have a node record
   :projection-tuples   (fn [scope]) -> [[from to scope] ...]
   :projection-count    (fn [scope]) -> int, unfiltered :projects-to count
   :member-live?        (fn [member-id]) -> bool
   :remove-synthetic!   (fn [synth-id]) -> {:edges-removed int ...}
   :remove-member!      (fn [synth-id member-id]) -> {:edges-removed int ...}"
  []
  {:synthetic-records get-all-synthetics
   :record-ids        synthetic-record-ids
   :projection-tuples projection-edge-tuples
   :projection-count  count-projection-edges
   :member-live?      member-resolves?
   :remove-synthetic! remove-synthetic-with-edges!
   :remove-member!    remove-member-cascade!})

(m/=> kg-synthetic-store [:=> [:cat] [:map [:synthetic-records ifn?] [:record-ids ifn?] [:projection-tuples ifn?] [:projection-count ifn?] [:member-live? ifn?] [:remove-synthetic! ifn?] [:remove-member! ifn?]]])

(defn synthetic-universe
  "Every synthetic GC can act on in scope: node records, plus one pseudo-record
   per synthetic id that has :projects-to edges but no node record. A
   pseudo-record carries ::orphaned-record? true, its edge targets as
   :kg-synthetic/members, and the first non-nil edge scope.

   Throws ex-info {:reason :synthetic-universe/vacuous} when no synth- edge
   source was derived while :projects-to edges exist in scope, so a broken
   derivation never reports a clean graph."
  [store scope]
  (let [records    (vec ((:synthetic-records store) scope))
        tuples     ((:projection-tuples store) scope)
        edge-count (or ((:projection-count store) scope) 0)]
    (when (and (empty? tuples) (pos? edge-count))
      (throw (ex-info "Synthetic universe derived from edges is empty but :projects-to edges exist"
                      {:reason :synthetic-universe/vacuous
                       :scope scope
                       :projection-edges edge-count
                       :records (count records)})))
    (let [known   ((:record-ids store))
          orphans (->> tuples
                       (remove (fn [[from]] (contains? known from)))
                       (group-by first)
                       (sort-by key)
                       (mapv (fn [[id ts]]
                               {:kg-synthetic/id      id
                                :kg-synthetic/scope   (some #(nth % 2) ts)
                                :kg-synthetic/members (vec (distinct (map second ts)))
                                ::orphaned-record?    true})))]
      (into records orphans))))

(m/=> synthetic-universe [:=> [:cat :map [:maybe :string]] [:vector :map]])

(defn gc-stale-synthetics!
  "Garbage-collect stale synthetic nodes. DRY-RUN BY DEFAULT.

   Universe = synthetic-universe (node records + synthetics whose record is
   gone but whose :projects-to edges survive). Selection set = orphaned
   records, blobs (member-count > blob-threshold), and synthetics with any
   dangling (non-resolving) member.

   Opts (single map, all optional):
   - :scope          restrict to one project scope (nil = all scopes)
   - :blob-threshold member-count above which a synthetic is a blob
                     (default `default-blob-threshold`)
   - :dry-run        DEFAULT true. Computes + reports the deletion set WITHOUT
                     mutating the KG.
   - :i-mean-it      must be literal true (with :dry-run false) to delete.
   - :snapshot-fn    optional 1-arg fn invoked with the full selection vector
                     immediately BEFORE any purge.
   - :store          synthetic GC store port (default `kg-synthetic-store`).

   Deletion cascades to :projects-to edges via the store's :remove-synthetic!.
   Throws when the universe is vacuous (see synthetic-universe).

   Returns {:dry-run bool :report {...} :selected-ids [...] :snapshot [...]
            :deleted {...}?}."
  [& [{:keys [scope blob-threshold dry-run i-mean-it snapshot-fn store]
       :or   {blob-threshold default-blob-threshold dry-run true}}]]
  (let [store        (or store (kg-synthetic-store))
        all          (synthetic-universe store scope)
        live?        (:member-live? store)
        selected     (filterv :stale? (map #(classify-synthetic % blob-threshold live?) all))
        selected-ids (mapv :id selected)
        report       (gc-report selected)
        execute?     (and (false? dry-run) (true? i-mean-it))]
    (log/error "[emergence/gc-fired] gc-stale-synthetics! invoked"
               {:scope scope :blob-threshold blob-threshold
                :dry-run (boolean dry-run) :i-mean-it (boolean i-mean-it)
                :execute? execute? :total-synthetics (count all)
                :selected (count selected-ids) :report report})
    (if-not execute?
      (do
        (when (and (false? dry-run) (not (true? i-mean-it)))
          (log/error "[emergence/gc-blocked] refusing delete without :i-mean-it true"
                     {:selected (count selected-ids)}))
        {:dry-run true :report report :selected-ids selected-ids :snapshot selected})
      (do
        (when snapshot-fn (snapshot-fn selected))
        (log/error "[emergence/gc-snapshot] pre-purge deletion-set snapshot"
                   {:scope scope :count (count selected-ids) :selected-ids selected-ids})
        (let [results       (mapv (:remove-synthetic! store) selected-ids)
              edges-removed (reduce + 0 (keep :edges-removed results))]
          (log/error "[emergence/gc-completed] stale synthetics deleted"
                     {:scope scope :synthetics-removed (count selected-ids)
                      :edges-removed edges-removed})
          {:dry-run false :report report :selected-ids selected-ids :snapshot selected
           :deleted  {:synthetics-removed (count selected-ids)
                      :edges-removed edges-removed}})))))

(m/=> gc-stale-synthetics! [:function
                              [:=> [:cat] :map]
                              [:=> [:cat [:map]] :map]])

(defn retract-dangling-synthetics!
  "Retract dangling (non-resolving) members from synthetics, cascading their
   :projects-to edges. A synthetic left with <2 live members, or whose node
   record is gone (edges only), is removed whole (edges cascaded). DRY-RUN BY
   DEFAULT.

   Opts: :scope, :dry-run (default true), :i-mean-it (literal true to mutate),
   :snapshot-fn (optional 1-arg fn invoked with the affected vector BEFORE any
   purge), :store (default `kg-synthetic-store`). Same guards as
   gc-stale-synthetics!; throws when the universe is vacuous.

   Returns {:dry-run bool :report {...} :affected [...] :results [...]?}."
  [& [{:keys [scope dry-run i-mean-it snapshot-fn store] :or {dry-run true}}]]
  (let [store    (or store (kg-synthetic-store))
        live?    (:member-live? store)
        all      (synthetic-universe store scope)
        affected (->> all
                      (map (fn [s]
                             (let [orphan? (boolean (::orphaned-record? s))]
                               {:id               (:kg-synthetic/id s)
                                :scope            (:kg-synthetic/scope s)
                                :member-count     (count (:kg-synthetic/members s))
                                :orphaned-record? orphan?
                                :dangling         (if orphan? [] (dangling-members s live?))})))
                      (filterv #(or (:orphaned-record? %) (seq (:dangling %)))))
        remove-whole? (fn [{:keys [orphaned-record? member-count dangling]}]
                        (or orphaned-record? (< (- member-count (count dangling)) 2)))
        report   {:synthetics-with-dangling (count (remove :orphaned-record? affected))
                  :orphaned-records         (count (filter :orphaned-record? affected))
                  :total-dangling-members   (reduce + 0 (map (comp count :dangling) affected))
                  :would-orphan             (count (filter remove-whole? affected))
                  :by-scope                 (frequencies (map :scope affected))}
        execute? (and (false? dry-run) (true? i-mean-it))]
    (log/error "[emergence/retract-dangling-fired] retract-dangling-synthetics! invoked"
               {:scope scope :dry-run (boolean dry-run) :i-mean-it (boolean i-mean-it)
                :execute? execute? :report report})
    (if-not execute?
      {:dry-run true :report report :affected affected}
      (do
        (when snapshot-fn (snapshot-fn affected))
        (log/error "[emergence/retract-dangling-snapshot] pre-purge snapshot"
                   {:scope scope :affected (count affected) :ids (mapv :id affected)})
        (let [results
              (mapv
               (fn [{:keys [id dangling] :as a}]
                 (if (remove-whole? a)
                   (assoc ((:remove-synthetic! store) id) :id id :action :removed-synthetic)
                   (do (doseq [m dangling] ((:remove-member! store) id m))
                       {:id id :action :retracted-members :members-removed (count dangling)})))
               affected)]
          (log/error "[emergence/retract-dangling-completed] dangling retracted"
                     {:scope scope :affected (count affected)})
          {:dry-run false :report report :affected affected :results results})))))

(m/=> retract-dangling-synthetics! [:function
                                       [:=> [:cat] :map]
                                       [:=> [:cat [:map]] :map]])
