;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;;
;; This file contains crystal intelligence algorithms developed
;; for the Hive MCP system. 
;; See LICENSE.

(ns hive-knowledge.crystal.hooks
  "Crystal lifecycle intelligence - promotion, decay, and cross-pollination algorithms.

   Extension points for post-crystallization lifecycle operations.
   Registry keys: :ch/a (promotions+emergence), :ch/b (decay), :ch/c (xpoll), :ch/d (memory-decay)"
  (:require [hive-knowledge.init :as init]
            [hive-knowledge.graph.emergence :as emergence]
            [taoensso.timbre :as log]
            [hive-dsl.result :as r]
            [hive-knowledge.crystal.lifecycle-budget :as lb]
            [hive-knowledge.graph.lifecycle-index :as li]
            [malli.core :as m]
            [hive-knowledge.crystal.lifecycle-schema :as ls]
            [hive-knowledge.crystal.xpoll-access :as xa]
            [hive-knowledge.host.memory-store :as host-store]
            [hive-knowledge.memory.read-answer :as read-answer]
            [hive-spi.memory.ports :as ports]))

;; =============================================================================
;; Configuration Constants
;; =============================================================================

(def ^:const default-promotion-threshold
  "Minimum confidence for co-access edge promotion to semantic edges."
  0.7)

(def ^:const default-promoted-confidence
  "Confidence assigned to newly promoted :depends-on edges."
  0.5)

(def ^:const default-promotion-limit
  "Maximum edges to evaluate per promotion cycle."
  20)

(def ^:const default-decay-staleness-days
  "Minimum days since last-verified before an edge is considered stale."
  30)

(def ^:const co-access-decay-rate
  "Confidence decay per cycle for co-access edges."
  0.05)

(def ^:const prune-threshold
  "Confidence below which edges are removed entirely."
  0.1)

(def ^:const default-decay-limit
  "Maximum edges to evaluate per decay cycle."
  100)

;; =============================================================================
;; Co-Access Edge Promotion (:ch/a)
;; =============================================================================

(defn- edge-attr
  "Attribute `k` of an edge. The host KG answers rows keyed :kg-edge/<k>;
   a bare arc map carries <k> itself. The host key wins when both exist."
  [edge k]
  (let [host-key (keyword "kg-edge" (name k))]
    (if (contains? edge host-key)
      (get edge host-key)
      (get edge k))))

(defn- promotion-candidates
  "The `limit` strongest edges as arcs {:from :to :confidence}, strongest
   first. An edge without a confidence counts as 0.0. Pure."
  [edges limit]
  (->> edges
       (map (fn [edge]
              {:from       (edge-attr edge :from)
               :to         (edge-attr edge :to)
               :confidence (or (edge-attr edge :confidence) 0.0)}))
       (sort-by :confidence >)
       (take limit)))

(defn- co-access-edge-promotable?
  "Check if a co-access arc meets promotion threshold."
  [arc threshold]
  (>= (or (:confidence arc) 0.0) threshold))

(defn promotion-decision
  "Pure decision: should a reinforcement trigger a promotion?

   Takes {:keys [relation confidence previous-confidence]} and a threshold.
   Returns :promote when relation is :co-accessed and confidence crossed
   the threshold on this reinforcement (previous below, new at or above).
   Returns nil otherwise (including :already-promoted via already-above)."
  [{:keys [relation confidence previous-confidence]} threshold]
  (when (and (= :co-accessed relation)
             confidence
             (>= confidence threshold)
             (or (nil? previous-confidence)
                 (< previous-confidence threshold)))
    :promote))

(defn handle-reinforce
  "Handler registered as :kg.edges/reinforce in the host extension registry.
   When a reinforcement carries a co-access edge across the threshold, adds
   one :depends-on edge between the pair unless one exists in either
   direction. Returns the new edge's add result, or nil when nothing is
   promoted."
  [{:keys [from to scope] :as reinforcement}]
  (when (= :promote (promotion-decision reinforcement default-promotion-threshold))
    (when-let [{:keys [check-edge-exists add-edge]} (init/get-kg-impl)]
      (when-not (or (check-edge-exists from to :depends-on)
                    (check-edge-exists to from :depends-on))
        (add-edge {:from        from
                   :to          to
                   :relation    :depends-on
                   :confidence  default-promoted-confidence
                   :source-type :inferred
                   :scope       scope
                   :created-by  "crystal-promotion"})))))

(defonce ^{:private true
            :doc "Where each bounded lifecycle walk resumes, keyed [op scope]:
                  {:cursor [millis eid] :pass-scanned n :pass-total n}.
                  In-process only: a restart begins a new pass, which
                  repeats no write that is not idempotent."}
  walk-state
  (atom {}))

(defn- walk-key [op scope] [op (if (coll? scope) (vec (sort scope)) scope)])

(defn- run-walk!
  "Drive one bounded walk of op `op` over `idx`, resuming at the saved (or
   given) cursor, and save where it stopped. `step` is a walk-pages step.
   Answers the walk-pages result plus :progress (lb/progress keys)."
  [op {:keys [scope cursor] :as opts} idx step acc]
  (let [cfg    (merge (lb/read-config) (select-keys opts [:page-size :max-rows :max-ms]))
        k      (walk-key op scope)
        saved  (get @walk-state k)
        start  (if (contains? opts :cursor) cursor (:cursor saved))
        fresh? (nil? start)
        total  (if (or fresh? (nil? (:pass-total saved)))
                 (li/-row-count idx)
                 (:pass-total saved))
        before (if fresh? 0 (or (:pass-scanned saved) 0))
        walk   (lb/walk-pages {:read-page (fn [c n] (li/-rows-after idx c n))
                               :clock     #(System/currentTimeMillis)
                               :page-size (:page-size cfg)
                               :max-rows  (:max-rows cfg)
                               :max-ms    (:max-ms cfg)
                               :cursor    start
                               :acc       acc}
                              step)
        seen   (+ before (:scanned walk))]
    (if (:end? walk)
      (swap! walk-state dissoc k)
      (swap! walk-state assoc k {:cursor (:cursor walk) :pass-scanned seen :pass-total total}))
    (assoc walk :cfg cfg
           :progress (lb/progress {:scanned      (:scanned walk)
                                   :pass-scanned seen
                                   :pass-total   total
                                   :done?        (:end? walk)
                                   :cursor       (:cursor walk)}))))

(defn- promote-row!
  "Promote one candidate row through `idx`: :skipped when a :depends-on edge
   joins the pair in either direction, else :promoted."
  [idx {:keys [confidence scope created-by]} row]
  (let [from (:kg-edge/from row) to (:kg-edge/to row)]
    (if (or (li/-edge-exists? idx from to :depends-on)
            (li/-edge-exists? idx to from :depends-on))
      :skipped
      (do (li/-add-edge! idx (cond-> {:from from :to to :relation :depends-on
                                      :confidence confidence :source-type :inferred}
                               (string? scope) (assoc :scope scope)
                               created-by (assoc :created-by created-by)))
          :promoted))))

(defn process-promotions
  "Bounded BACKFILL of co-access -> :depends-on promotion. New promotions
   happen at reinforcement time (`handle-reinforce`); this pass finds the
   edges that crossed the threshold before that seam existed.

   Input: {:keys [scope created-by threshold confidence limit
                  cursor page-size max-rows max-ms]}
   Output: {:promoted :skipped :below :errors :evaluated
            :scanned :remaining :done? :cursor}

   Walks the :kg-edge/last-verified index from where the previous call
   stopped, at most `limit` promotable rows evaluated (default
   [:kg-lifecycle :budget :promotion-limit]) and at most the per-call row
   and time caps. :below counts the :co-accessed rows of the scope seen
   under the threshold. :remaining is the rows of the pass not yet walked;
   :done? true ends a pass and the next call starts another.

   Registry key: :ch/a"
  [{:keys [threshold confidence limit scope created-by]
    :or {threshold  default-promotion-threshold
         confidence default-promoted-confidence}
    :as opts}]
  (let [opts  (or opts {})
        idx   (li/current)
        limit (or limit (:promotion-limit (lb/read-config)))
        step  (fn [acc rows]
                (let [left     (- limit (:evaluated acc))
                      cand?    (set (map :kg-edge/id (lb/promotion-candidates rows threshold scope)))
                      consumed (lb/take-until-writes rows #(cand? (:kg-edge/id %)) left)
                      below    (count (filter #(and (= :co-accessed (:kg-edge/relation %))
                                                    (lb/in-scope? scope %)
                                                    (not (cand? (:kg-edge/id %))))
                                              consumed))
                      acc'     (reduce (fn [a row]
                                         (if-not (cand? (:kg-edge/id row))
                                           a
                                           (-> (try (update a (promote-row! idx {:confidence confidence
                                                                                  :scope scope
                                                                                  :created-by created-by}
                                                                            row) inc)
                                                    (catch Exception _ (update a :errors inc)))
                                               (update :evaluated inc))))
                                       (update acc :below + below)
                                       consumed)]
                  {:acc acc' :consumed consumed :stop? (>= (:evaluated acc') limit)}))
        walk  (if (pos? limit)
                (run-walk! :promotions opts idx step
                           {:promoted 0 :skipped 0 :below 0 :errors 0 :evaluated 0})
                {:acc {:promoted 0 :skipped 0 :below 0 :errors 0 :evaluated 0}
                 :progress {:scanned 0 :remaining nil :done? false :cursor nil}})
        result (merge (:acc walk) (:progress walk))]
    (when (pos? (:promoted result))
      ;; Fire-and-forget: new :depends-on edges feed emergence scoring.
      (future
        (try
          (let [er (emergence/detect-and-create! {:scope scope
                                                  :max-clusters 10
                                                  :min-cluster-size 3})]
            (log/info "emergence: detected" (:detected er)
                      "created" (:created er) "scope" scope))
          (catch Throwable t
            (log/warn "emergence: failed" (ex-message t))))))
    result))

;; =============================================================================
;; Edge Confidence Decay (:ch/b)
;; =============================================================================

(defn- last-verified-ts
  "Edge's last-verified timestamp as epoch millis (0 = unknown).
   Reads host keys through edge-attr."
  [edge]
  (if-let [lv (edge-attr edge :last-verified)]
    (if (instance? java.util.Date lv)
      (.getTime ^java.util.Date lv)
      0)
    0))

(defn decay-plan
  "Pure function: given a seq of host-shaped edges, produce a plan of
   actions (:fresh, :decay or :prune) for stale :co-accessed edges only.

   - Normalises host keys (:kg-edge/id etc.) through edge-attr.
   - Keeps ONLY edges whose relation is :co-accessed (decision D2).
   - Orders by oldest last-verified first.
   - Takes at most `limit` edges.
   - A stale edge (last-verified older than staleness-days) decays
     confidence by co-access-decay-rate.
   - An edge that would fall below prune-threshold is marked :prune.
   - A non-stale edge is marked :fresh.
   - Semantic relations (:refines, :implements, :depends-on) are NOT
     returned (decision D2).
   - An edge with no :last-verified, or one at epoch 0, is considered
     stale when `now-millis` is past the staleness window (as it always
     is in production).

   Returns a vector of plan-entry maps, each:
     {:op :fresh :id ...}
     {:op :decay :id ... :confidence <new>}
     {:op :prune :id ...}"
  [edges now-millis {:keys [staleness-days limit]
                     :or {staleness-days default-decay-staleness-days
                          limit          default-decay-limit}}]
  (let [staleness-ms (* staleness-days 24 60 60 1000)
        co-access? (fn [e] (= :co-accessed (edge-attr e :relation)))]
    (->> edges
         (filter co-access?)
         (sort-by last-verified-ts)
         (take limit)
         (mapv (fn [e]
                 (let [id (edge-attr e :id)
                       ts (last-verified-ts e)]
                   (if (> (- now-millis ts) staleness-ms)
                     (let [old (or (edge-attr e :confidence) 1.0)
                           new (- old co-access-decay-rate)]
                       (if (< new prune-threshold)
                         {:op :prune :id id}
                         {:op :decay :id id :confidence new}))
                     {:op :fresh :id id})))))))

(defn process-decay
  "Decay confidence of :co-accessed edges not verified within the
   staleness window (decision D2). Semantic edges are never decayed.

   Input: {:keys [scope created-by staleness-days limit
                  cursor page-size max-rows max-ms]}
   Output: {:decayed :pruned :fresh :errors :evaluated
            :scanned :remaining :done? :cursor}

   Walks the :kg-edge/last-verified index oldest first from where the
   previous call stopped, so only stale rows are read: the walk ends at the
   first row inside the staleness window (every later row is newer) and
   the pass starts over on the next call. Per call it writes at most
   `limit` edges (default [:kg-lifecycle :budget :decay-limit]) and reads at
   most the per-call row and time caps. Each written edge follows
   `decay-plan`. :fresh is 1 when the walk reached the fresh rows, else 0.

   Registry key: :ch/b"
  [{:keys [staleness-days limit scope]
    :or {staleness-days default-decay-staleness-days}
    :as opts}]
  (let [opts   (or opts {})
        idx    (li/current)
        limit  (or limit (:decay-limit (lb/read-config)))
        now    (System/currentTimeMillis)
        cutoff (lb/stale-cutoff now staleness-days)
        zero   {:decayed 0 :pruned 0 :fresh 0 :errors 0 :evaluated 0}
        step   (fn [acc rows]
                 (let [{cand :rows stale :consumed fresh? :fresh-reached?}
                       (lb/decay-candidates rows cutoff scope)
                       left     (- limit (:evaluated acc))
                       cand?    (set (map :kg-edge/id cand))
                       consumed (lb/take-until-writes stale #(cand? (:kg-edge/id %)) left)
                       taken    (filterv #(cand? (:kg-edge/id %)) consumed)
                       plan     (decay-plan taken now {:staleness-days staleness-days
                                                       :limit (max 1 (count taken))})
                       acc'     (reduce (fn [a {:keys [op id confidence]}]
                                          (-> (try (case op
                                                     :decay (do (li/-update-confidence! idx id confidence)
                                                                (update a :decayed inc))
                                                     :prune (do (li/-remove-edge! idx id)
                                                                (update a :pruned inc))
                                                     :fresh (update a :fresh inc))
                                                   (catch Exception _ (update a :errors inc)))
                                              (update :evaluated inc)))
                                        acc
                                        (if (seq taken) plan []))
                       all?     (= (count consumed) (count stale))]
                   {:acc      (cond-> acc' (and fresh? all?) (assoc :fresh 1))
                    :consumed consumed
                    :end?     (and fresh? all?)
                    :stop?    (>= (:evaluated acc') limit)}))
        walk   (if (pos? limit)
                 (run-walk! :decay opts idx step zero)
                 {:acc zero :progress {:scanned 0 :remaining nil :done? false :cursor nil}})]
    (merge (:acc walk) (:progress walk))))

;; =============================================================================
;; Cross-Pollination (:ch/c)
;; =============================================================================

(defn- scope-eligible?
  "Check if entry is eligible for cross-pollination promotion."
  [entry]
  ;; Delegate to crystal scope logic
  (when-let [crystal (init/get-crystal-impl)]
    ((:scope-eligible? crystal) entry)))

(defn- scope-tiers
  "Calculate number of tiers to promote based on cross-project access."
  [entry]
  ;; Delegate to crystal scope logic
  (when-let [crystal (init/get-crystal-impl)]
    ((:scope-tiers crystal) entry)))

(defn- shift-duration
  "Shift duration by N tiers."
  [current-duration direction]
  ;; Delegate to duration logic
  (when-let [dur (init/get-duration-impl)]
    ((:shift-duration dur) current-duration direction)))

(defn- calculate-expires
  "Calculate expiration timestamp for a duration."
  [duration]
  (when-let [dur (init/get-duration-impl)]
    ((:calculate-expires dur) duration)))

(defn- query-entries
  "Query memory entries with options."
  [& {:keys [limit include-expired?]}]
  (when-let [chroma (init/get-chroma-impl)]
    ((:query-entries chroma) :limit limit :include-expired? include-expired?)))

(defn- update-entry!
  "Update memory entry."
  [id params]
  (when-let [chroma (init/get-chroma-impl)]
    ((:update-entry chroma) id params)))

(defn- embedding-configured?
  "Check if embedding backend is configured."
  []
  (init/embedding-configured?))

(defn- promote-entry-by-tiers!
  "Promote an entry by N duration tiers."
  [entry tiers]
  (let [id (:id entry)
        original-duration (:duration entry)]
    (loop [current-duration original-duration
           remaining tiers]
      (if (or (zero? remaining) (= current-duration "permanent"))
        (if (= current-duration original-duration)
          {:id id :promoted false :duration current-duration}
          (let [expires (calculate-expires current-duration)
                _updated (update-entry! id {:duration current-duration
                                            :expires (or expires "")})]
            {:id id
             :promoted true
             :old_duration original-duration
             :new_duration current-duration
             :tiers_promoted (- tiers remaining)}))
        (let [{:keys [new-duration changed?]} (shift-duration current-duration +1)]
          (if changed?
            (recur new-duration (dec remaining))
            (if (= current-duration original-duration)
              {:id id :promoted false :duration current-duration}
              (let [expires (calculate-expires current-duration)
                    _updated (update-entry! id {:duration current-duration
                                                :expires (or expires "")})]
                {:id id
                 :promoted true
                 :old_duration original-duration
                 :new_duration current-duration
                 :tiers_promoted (- tiers remaining)}))))))))

(declare get-current-project-id)

(defn- xpoll-store-query
  "One bounded read of the cross-pollination scan (`xa/candidate-queries`
   opts). Through the host store port, which honours :tags and :order-by;
   without a resolvable store, through the facade, which drops :order-by and
   answers the unordered first rows. A failed read is no entries."
  [{:keys [tags limit include-expired?] :as opts}]
  (if-let [store (try (host-store/get-store) (catch Exception _ nil))]
    (read-answer/entries :xpoll-candidates (ports/query-entries store opts))
    (read-answer/entries :xpoll-candidates
                         (when-let [chroma (init/get-chroma-impl)]
                           ((:query-entries chroma) :tags tags :limit limit
                            :include-expired? include-expired?)))))

(defn process-cross-pollination
  "Run bounded cross-pollination auto-promotion cycle.

   Input: {:keys [directory limit] :or {limit 100}}
   Output: {:promoted n :candidates n :total-scanned n}

   Scans memory entries for cross-project access patterns and promotes
   entries up the duration hierarchy based on usage breadth.

   Registry key: :ch/c"
  [{:keys [limit directory]}]
  (r/try-effect* :process-cross-pollination-failed
    (if-not (embedding-configured?)
          {:promoted 0 :candidates 0 :total-scanned 0 :error "chroma-not-configured"}
          (let [limit-val (or (some-> limit int) 100)
                all-entries (xa/scan-candidates xpoll-store-query
                                                (get-current-project-id directory)
                                                limit-val)
                candidates (filter scope-eligible? all-entries)
                results (vec (for [entry candidates
                                   :let [tiers (scope-tiers entry)]
                                   :when (pos? tiers)]
                               (try
                                 (promote-entry-by-tiers! entry tiers)
                                 (catch Exception e
                                   {:id (:id entry) :promoted false :error (.getMessage e)}))))
                promoted-count (count (filter :promoted results))]
            {:promoted promoted-count
             :candidates (count candidates)
             :total-scanned (count all-entries)
             :entries (mapv #(select-keys % [:id :promoted :old_duration :new_duration :tiers_promoted])
                            results)}))))

;; =============================================================================
;; Memory Decay (:ch/d)
;; =============================================================================

(defn- cleanup-expired!
  "Remove expired memory entries."
  []
  (init/cleanup-expired!))

(defn- matches-scope?
  "Check if entry matches scope filter."
  [entry scope-filter]
  (when-let [scope (init/get-scope-impl)]
    ((:matches-scope? scope) entry scope-filter)))

(defn- make-scope-tag
  "Create scope tag from project ID."
  [project-id]
  (when-let [scope (init/get-scope-impl)]
    ((:make-scope-tag scope) project-id)))

(defn- get-current-project-id
  "Get project ID from directory."
  [directory]
  (when-let [scope (init/get-scope-impl)]
    ((:get-current-project-id scope) directory)))

(defn- apply-decay!
  "Apply decay to a single entry based on access patterns."
  [entry opts]
  ;; Delegate to decay implementation
  (when-let [decay (init/get-decay-impl)]
    ((:apply-decay decay) entry opts)))

(defn process-memory-decay
  "Bounded, idempotent decay cycle for memory entries.

   Input: {:keys [directory limit] :or {limit 50}}
   Output: {:decayed n :expired n :total-scanned n}

   Scans memory entries, removes expired ones, and applies decay to
   under-accessed entries based on recency and access patterns.

   Registry key: :ch/d"
  [{:keys [directory limit]}]
  (r/try-effect* :process-memory-decay-failed
    (let [limit-val (or (some-> limit int) 50)
              cleanup-result (try
                               (cleanup-expired!)
                               (catch Exception e
                                 {:count 0 :deleted-ids []
                                  :error (.getMessage e)}))
              expired-count (or (:count cleanup-result) 0)
              cleanup-error (:error cleanup-result)
              all-entries (query-entries :limit limit-val
                                         :include-expired? false)
              project-id (get-current-project-id directory)
              scope-filter (make-scope-tag project-id)
              scoped-entries (filter #(matches-scope? % scope-filter) all-entries)
              opts {:access-threshold 3 :recency-days 7}
              applied (vec (keep #(apply-decay! % opts) scoped-entries))
              result (cond-> {:decayed (count applied)
                              :expired expired-count
                              :total-scanned (count scoped-entries)
                              :error nil}
                       cleanup-error (assoc :cleanup-error cleanup-error))]
          result)))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> decay-plan
      [:=> [:cat [:sequential :map] pos-int? ls/DecayPlanOpts] ls/DecayPlanEntries])

(m/=> process-promotions [:=> [:cat ls/PromotionOpts] ls/PromotionReport])

(m/=> promotion-decision [:=> [:cat ls/Reinforcement number?] ls/PromotionDecision])

(m/=> handle-reinforce [:=> [:cat ls/Reinforcement] :any])

(m/=> process-decay [:=> [:cat ls/DecayCycleOpts] ls/DecayReport])

(m/=> process-cross-pollination [:=> [:cat ls/CycleOpts] ls/XpollResult])

(m/=> process-memory-decay [:=> [:cat ls/CycleOpts] ls/MemoryDecayResult])

(comment
  ;; Example usage
  (process-promotions {:scope "hive-mcp" :created-by "crystallize-session"})
  ;; => {:promoted 3 :skipped 1 :below 2 :evaluated 6}

  (process-decay {:scope "hive-mcp" :created-by "crystallize-session"})
  ;; => {:decayed 5 :pruned 2 :fresh 18 :evaluated 25}

  (process-cross-pollination {:directory "/home/user/project" :limit 100})
  ;; => {:promoted 4 :candidates 12 :total-scanned 100}

  (process-memory-decay {:directory "/home/user/project" :limit 50})
  ;; => {:decayed 3 :expired 2 :total-scanned 45}
  )