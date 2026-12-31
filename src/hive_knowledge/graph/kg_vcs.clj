;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.kg-vcs
  "KG-VCS Intelligence — decision layer for KG versioning.

   The VCS plumbing (branch!, checkout, merge!, etc.) stays in
   hive-mcp's versioning.clj — pure infrastructure. This namespace
   provides the intelligence layer:

   - Auto-snapshot decisions (when to snapshot, not just on every wrap)
   - Snapshot metadata enrichment (themes, clusters, diffs)
   - VCS-aware wrap hooks
   - Branch strategy intelligence
   - Per-ling branch isolation (ling-systems registry)
   - Merge-on-wrap lifecycle

   Renamed from hive-knowledge.graph.yggdrasil 2026-05-08 to free the
   yggdrasil ns for the external replikativ/yggdrasil dependency."
  (:require [hive-knowledge.graph.digest :as digest]
            [hive-knowledge.graph.synthetic]
            [hive-knowledge.host.kg :as edges]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-dsl.result :as r :refer [rescue]]
            [hive-knowledge.graph.edge-reader :as er]
            [malli.core :as m]
            [hive-dsl.resolve :refer [try-resolve]]))

;; -----------------------------------------------------------------------------
;; Bindings (relocated to top so consts + atoms exist before the fns that use
;; them. Forward-decl the private helper fns the public fns call.)
;; -----------------------------------------------------------------------------

(def ^:const min-node-delta-for-snapshot
  "Minimum new nodes since last snapshot to warrant a new one."
  3)

(def ^:const min-edge-delta-for-snapshot
  "Minimum new edges since last snapshot to warrant a new one."
  5)

(def ^:const snapshot-cooldown-ms
  "Minimum ms between snapshots (prevent snapshot spam)."
  (* 5 60 1000))

(def ^:dynamic *ling-id*
  "When bound, routes KG operations to the ling's branch.
   Thread-local by nature — safe for concurrent MCP handlers."
  nil)

(defonce ^:private ling-systems (atom {}))
(defonce ^:private last-snapshot-time (atom 0))

(declare versioning-fn
         get-versioning-status get-snapshot-id
         get-history get-branches)

(defn merge-ling!
  "Merge a ling's branch back to :main and remove from registry.

   Called during wrap/complete. Uses :theirs-wins strategy
   (KG edges are additive/idempotent).

   Input:  ling-id — string (slave-id)
   Output: {:merged true :branch-name kw :diff ...} or {:merged false :reason str}

   Registry key: :yg/merge-ling"
  [ling-id]
  (try
    (if-let [ling-info (get @ling-systems ling-id)]
      (let [branch-name (:branch-name ling-info)
            lock-obj    (:lock ling-info)
            checkout-fn (versioning-fn "checkout")
            merge-fn    (versioning-fn "merge!")
            diff-fn     (versioning-fn "diff")
            conflicts-fn (versioning-fn "conflicts")]
        (if-not (and checkout-fn merge-fn)
          {:merged false :reason "versioning functions not available"}
          ;; Serialize merge per ling
          (locking lock-obj
            (let [;; Detect conflicts (informational only)
                  conflict-list (when conflicts-fn
                                  (conflicts-fn :main branch-name))
                  _ (when (seq conflict-list)
                      (log/warn "merge-ling! conflicts detected (proceeding with theirs-wins)"
                                {:ling-id ling-id :conflicts (count conflict-list)}))
                  ;; Capture diff before merge
                  pre-diff (when diff-fn
                             (rescue nil
                               (diff-fn :main branch-name)))
                  ;; Checkout main, merge ling branch
                  _ (checkout-fn :main)
                  _ (merge-fn branch-name {:tx-meta {:merged-from (name branch-name)
                                                     :ling-id ling-id
                                                     :strategy :theirs-wins}})]
              ;; Remove from registry
              (swap! ling-systems dissoc ling-id)
              (log/info "merge-ling! completed" {:ling-id ling-id :branch branch-name})
              {:merged true
               :branch-name branch-name
               :ling-id ling-id
               :conflicts (count (or conflict-list []))
               :diff pre-diff}))))
      {:merged false :reason "ling not registered" :ling-id ling-id})
    (catch Exception e
      (log/error "merge-ling! failed:" (.getMessage e))
      {:merged false :reason (.getMessage e) :ling-id ling-id})))

(defn suggest-branch-name
  "Generate a branch name from current task context.

   Analyzes active tasks, current session, and KG themes to
   suggest a descriptive branch name.

   Input: {:keys [task-title agent-id scope]}
   Output: {:suggested-name :alternatives [...]}

   Registry key: :yg/suggest-branch"
  [{:keys [task-title agent-id scope]}]
  (let [;; Clean task title into a branch-friendly name
        clean (fn [s]
                (when s
                  (-> s
                      str/lower-case
                      (str/replace #"[^a-z0-9\s-]" "")
                      str/trim
                      (str/replace #"\s+" "-")
                      (->> (take 40)
                           (apply str)))))
        ;; Blank or symbol-only titles clean to "" — fall back to a
        ;; sensible default so the suggestion is never an empty string.
        base-name (let [c (clean task-title)]
                    (if (seq c) c "task"))
        agent-prefix (when agent-id
                       (str (clean (str agent-id)) "/"))
        primary (str (or agent-prefix "") base-name)
        ;; Generate alternatives
        timestamp (-> (java.time.LocalDate/now)
                      (.format (java.time.format.DateTimeFormatter/ofPattern "MMdd")))
        alternatives [(str primary "-" timestamp)
                      (str "exp/" base-name)
                      (when scope (str scope "/" base-name))]]
    {:suggested-name primary
     :alternatives (vec (remove nil? alternatives))}))
(m/=> suggest-branch-name
  [:=> [:cat [:map
              [:task-title {:optional true} [:maybe :string]]
              [:agent-id {:optional true} :any]
              [:scope {:optional true} [:maybe :string]]]]
   [:map [:suggested-name [:string {:min 1}]] [:alternatives [:vector :string]]]])

(defn branch-for-ling!
  "Create a KG branch for a ling, register in ling-systems.

   Called after spawn succeeds. Uses suggest-branch-name for naming.

   Input:  ling-id — string (slave-id)
           opts    — optional {:task-title :scope}
   Output: {:branch-name kw :ling-id str} or nil on failure

   Registry key: :yg/branch-for-ling"
  ([ling-id] (branch-for-ling! ling-id {}))
  ([ling-id {:keys [task-title scope]}]
   (try
     (let [branch-fn (versioning-fn "branch!")
           status-fn (versioning-fn "status")]
       (if-not (and branch-fn status-fn)
         (do (log/debug "branch-for-ling!: versioning not available") nil)
         (let [status (status-fn)
               _ (when-not (:available status)
                   (throw (ex-info "Versioning not available" {:status status})))
               ;; Generate branch name
               suggestion (suggest-branch-name {:task-title (or task-title ling-id)
                                                :agent-id ling-id
                                                :scope scope})
               branch-name (keyword (:suggested-name suggestion))
               ;; Create branch from :main
               _ (branch-fn branch-name :main)]
           (swap! ling-systems assoc ling-id
                  {:branch-name branch-name
                   :created-at  (java.util.Date.)
                   :lock        (Object.)})
           (log/info "branch-for-ling! created branch"
                     {:ling-id ling-id :branch branch-name})
           {:branch-name branch-name :ling-id ling-id})))
     (catch Exception e
       (log/warn "branch-for-ling! failed:" (.getMessage e))
       nil))))

(defn ling-merge-strategy
  "Analyze diff between ling branch and main, decide merge strategy.

   Input: {:keys [ling-id]}
   Output: {:strategy :theirs-wins|:manual-review
            :edge-count int
            :conflicts int
            :recommendation str}

   Registry key: :yg/ling-merge-strategy"
  [{:keys [ling-id]}]
  (r/try-effect* :ling-merge-strategy-failed
    (if-let [ling-info (get @ling-systems ling-id)]
          (let [branch-name (:branch-name ling-info)
                conflicts-fn (versioning-fn "conflicts")
                conflict-list (when conflicts-fn
                                (try (conflicts-fn :main branch-name)
                                     (catch Exception _ [])))
                n-conflicts (count (or conflict-list []))]
            {:strategy (if (zero? n-conflicts) :theirs-wins :theirs-wins) ;; always theirs-wins for KG
             :conflicts n-conflicts
             :branch-name branch-name
             :recommendation (if (zero? n-conflicts)
                               "clean merge — no conflicts"
                               (str n-conflicts " conflicts — theirs-wins (KG edges are idempotent)"))})
          {:strategy :skip :reason "ling not registered"})))

(defn find-merge-candidates
  "Identify branches ready for merge.

   Criteria:
   - Branch has diverged from main (has unique commits)
   - No obvious conflicts (heuristic: no overlapping node modifications)
   - Complementary knowledge (adds nodes/edges not in main)

   Input: {:keys [scope]}
   Output: [{:branch :commits :divergence :recommendation}]

   Registry key: :yg/merge-candidates"
  [{:keys []}]
  (try
    (let [status (get-versioning-status)]
      (if-not (:available status)
        {:candidates [] :error "versioning-unavailable"}
        (let [branches (or (:branches status) [])
              current (or (:branch status) :main)
              other-branches (remove #(= % current) branches)]
          {:candidates
           (vec
            (for [branch other-branches]
              (let [history (get-history {:limit 5})
                    commit-count (count (or history []))]
                {:branch (name branch)
                 :commits commit-count
                 :recommendation (cond
                                   (zero? commit-count) "empty — safe to delete"
                                   (<= commit-count 3)  "small — safe to merge"
                                   :else                 "review recommended")})))
           :current-branch (when current (name current))
           :total-branches (count branches)})))
    (catch Exception e
      (log/error "find-merge-candidates failed:" (.getMessage e))
      {:candidates [] :error (.getMessage e)})))

(defn post-merge-enrichment
  "Create summary synthetic node from merged diff.
   Called after merge-ling! succeeds.

   Input: {:keys [ling-id diff branch-name]}
   Output: {:synthetic-id str} or nil

   Registry key: :yg/post-merge-enrich"
  [{:keys [ling-id diff branch-name]}]
  (try
    (when diff
      (let [create-fn (try-resolve 'hive-knowledge.graph.synthetic/create-synthetic!)]
        (when create-fn
          (let [synth-id (create-fn
                          {:type :workflow-step
                           :members [(str "ling:" ling-id) (str "branch:" (name (or branch-name :unknown)))]
                           :confidence 0.7
                           :label (str "Merge: " (name (or branch-name :unknown)) " → main")
                           :scope (str "ling:" ling-id)})]
            (log/debug "post-merge-enrichment created synthetic" synth-id)
            {:synthetic-id synth-id}))))
    (catch Exception e
      (log/debug "post-merge-enrichment failed:" (.getMessage e))
      nil)))

(defn enrich-snapshot-meta
  "Attach thematic tags + digest summary to a snapshot.

   Takes raw snapshot data and enriches it with:
   - Top cluster themes from current KG state
   - Node count / edge count
   - Session context

   Input: snapshot-data map, harvested session data
   Output: enriched snapshot-data map

   Registry key: :yg/enrich-snap"
  [snapshot-data harvested]
  (try
    (let [;; Get quick cluster summary (limited for performance)
          clusters (digest/cluster-themes {:limit 5})
          themes (mapv :theme (take 3 clusters))
          summary (:summary harvested)
          _session (or (:session harvested) "unknown")]
      (merge snapshot-data
             {:kg-snapshot/themes (pr-str themes)
              :kg-snapshot/cluster-count (count clusters)
              :kg-snapshot/top-theme (first themes)
              :kg-snapshot/session-summary (pr-str summary)
              :kg-snapshot/enriched? true}))
    (catch Exception e
      (log/debug "Snapshot enrichment failed, returning base data:" (.getMessage e))
      snapshot-data)))

(defn should-snapshot?
  "Predicate: is the current KG state worth snapshotting?

   Checks:
   1. Cooldown — at least snapshot-cooldown-ms since last snapshot
   2. Edge delta — enough new edges since last wrap
   3. Node delta — enough new nodes
   4. New node types — new relation types introduced

   Input: harvested session data (from harvest-all)
   Output: boolean

   Registry key: :yg/should-snap?"
  [harvested]
  (try
    (let [;; Check cooldown
          now (System/currentTimeMillis)
          last-snap @last-snapshot-time
          cooldown-ok? (> (- now last-snap) snapshot-cooldown-ms)

          ;; Check if versioning is available
          status (get-versioning-status)
          available? (:available status)]

      (if-not (and cooldown-ok? available?)
        false
        ;; Check content thresholds
        (let [summary (:summary harvested)
              progress-count (or (:progress-count summary) 0)
              task-count (or (:task-count summary) 0)
              commit-count (or (:commit-count summary) 0)
              created-count (or (:created-count summary) 0)
              _accessed-count (or (:accessed-count summary) 0)
              ;; Any meaningful activity warrants a snapshot
              has-activity? (or (>= created-count min-node-delta-for-snapshot)
                                (>= (+ progress-count task-count) min-edge-delta-for-snapshot)
                                (pos? commit-count))]
          (when has-activity?
            (log/debug "Yggdrasil: snapshot warranted"
                       {:created created-count
                        :progress progress-count
                        :tasks task-count
                        :commits commit-count}))
          has-activity?)))
    (catch Exception e
      (log/debug "should-snapshot? check failed:" (.getMessage e))
      ;; On error, default to true (better to snapshot than to miss)
      true)))

(defn checkout-ling
  "Get the branch name for a ling, or nil if not registered.
   Falls back to nil (meaning use global/main)."
  [ling-id]
  (get-in @ling-systems [ling-id :branch-name]))

(defn ling-branch-info
  "Get full ling branch info. Returns {:branch-name :created-at} or nil."
  [ling-id]
  (when-let [info (get @ling-systems ling-id)]
    (dissoc info :lock)))

(defn record-snapshot!
  "Record that a snapshot was taken (for cooldown tracking)."
  []
  (reset! last-snapshot-time (System/currentTimeMillis)))

(defn incremental-diff
  "Compute what changed between two snapshots.

   Delegates to kg-digest/snapshot-diff for the actual computation,
   adding VCS-specific metadata (branch, snapshot IDs).

   Input: {:keys [snapshot-a snapshot-b scope]}
     snapshot-a: snapshot ID for older state (required)
     snapshot-b: snapshot ID for newer state (default: current)
   Output: snapshot-diff result + VCS metadata

   Registry key: :yg/diff"
  [{:keys [snapshot-a snapshot-b scope]}]
  (try
    (let [status (get-versioning-status)
          current-snap (or snapshot-b (get-snapshot-id))
          ;; For now, we compare current edges vs empty (full state diff)
          ;; Future: load edges from specific snapshot via Datahike as-of.
          ;; Scoped reads use the scope index; unscoped ones are capped.
          current-edges (er/scoped-or-capped scope)
          diff-result (digest/snapshot-diff {:edges-a [] ;; TODO: load from snapshot-a via Datahike
                                             :edges-b current-edges
                                             :scope scope})]
      (merge diff-result
             {:snapshot-a (or snapshot-a "genesis")
              :snapshot-b current-snap
              :branch (when-let [b (:branch status)] (name b))
              :versioning-available? (:available status)}))
    (catch Exception e
      (log/error "incremental-diff failed:" (.getMessage e))
      {:error (.getMessage e)
       :snapshot-a snapshot-a
       :snapshot-b snapshot-b})))

(defn cleanup-ling!
  "Delete a ling's branch and remove from registry without merging.
   Used for failed/killed lings.

   Input:  ling-id — string
   Output: {:cleaned true :branch-name kw} or {:cleaned false :reason str}

   Registry key: :yg/cleanup-ling"
  [ling-id]
  (try
    (if-let [ling-info (get @ling-systems ling-id)]
      (let [branch-name (:branch-name ling-info)
            delete-fn (versioning-fn "delete-branch!")]
        (when delete-fn
          (rescue nil
            (delete-fn branch-name)))
        (swap! ling-systems dissoc ling-id)
        (log/info "cleanup-ling! removed branch" {:ling-id ling-id :branch branch-name})
        {:cleaned true :branch-name branch-name :ling-id ling-id})
      {:cleaned false :reason "ling not registered" :ling-id ling-id})
    (catch Exception e
      (log/warn "cleanup-ling! failed:" (.getMessage e))
      {:cleaned false :reason (.getMessage e) :ling-id ling-id})))

(defn all-ling-branches
  "List all active ling branches. Returns [{:ling-id :branch-name :created-at}]."
  []
  (mapv (fn [[ling-id info]]
          {:ling-id ling-id
           :branch-name (:branch-name info)
           :created-at (:created-at info)})
        @ling-systems))

(defn- get-versioning-status
  "Resolve versioning status from hive-mcp.
   Returns {:available bool :branch kw :snapshot-id str :branches [...]} or nil."
  []
  (rescue nil
    (when-let [status-fn (try-resolve 'hive-mcp.knowledge-graph.versioning/status)]
          (status-fn))))

(defn- get-snapshot-id
  "Get current snapshot ID."
  []
  (rescue nil
    (when-let [snap-fn (try-resolve 'hive-mcp.knowledge-graph.versioning/snapshot-id)]
          (snap-fn))))

(defn- versioning-fn
  "Resolve a versioning function from hive-mcp. Returns var or nil."
  [fn-name]
  (try-resolve (symbol "hive-mcp.knowledge-graph.versioning" fn-name)))

(defn- get-history
  "Get commit history."
  [opts]
  (rescue nil
    (when-let [history-fn (try-resolve 'hive-mcp.knowledge-graph.versioning/history)]
          (history-fn opts))))

(defmacro with-ling-system
  "Execute body with serialized access to a ling's system.
   Acquires per-ling lock and binds *ling-id*.

   Usage:
     (with-ling-system \"ling-42\"
       (edges/add-edge! {...}))  ;; writes to ling branch"
  [ling-id & body]
  `(let [lid# ~ling-id
         info# (get @ling-systems lid#)]
     (if-not info#
       ;; No branch registered — run without ling context
       (do ~@body)
       (locking (:lock info#)
         (binding [*ling-id* lid#]
           ~@body)))))

(defmacro with-ling-kg
  "Bind *ling-id* and ensure the ling's branch exists.
   Creates branch on-demand if missing (lazy registration).

   Usage:
     (with-ling-kg \"ling-42\"
       (conn/transact! [...]))  ;; routes to ling branch"
  [ling-id & body]
  `(let [lid# ~ling-id]
     (when-not (get @ling-systems lid#)
       (branch-for-ling! lid#))
     (binding [*ling-id* lid#]
       ~@body)))

;; (bindings relocated to top of file)
