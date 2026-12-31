;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.memory.kgmem
  "IKGMem — segregated, read-only memory+KG facade for logic-search.

   ## Why a new protocol

   IKGStore exposes raw Datalog (`query`, `transact!`, `entity`, ...) — too
   low-level for the logic-search stage to depend on. IMemoryStore mixes
   CRUD, semantic search, expiration, and connection lifecycle — also more
   surface than logic-search needs. Per ISP, logic-search should depend on
   the *minimum* surface that lets it compose miniKanren goals.

   Per DIP, the logic-search namespace is high-level policy (what queries
   mean) and must depend on an abstraction; concrete stores (Datahike,
   in-memory test double) are low-level details that implement IKGMem.

   ## Surface (5 methods)

     mem-tags-of    id            → #{tag-strings}
     mem-edges-from id relation   → seq of {:to   target-id}
     mem-edges-to   id relation   → seq of {:from source-id}
     mem-meta       id            → {:type :scope :created} | nil
     mem-window     seeds depth [opts] → coll of ids reachable in ≤depth hops

   `relation = nil` ⇒ all relations. `depth = 1` is the typical hydration
   hop for stage-logic-rerank.

   ## Edge tiers

   `mem-window` walks only edges whose provenance tier is in
   `graph.edge-tiers/default-expansion-tiers` (#{:curated :derived}). The
   statistical tier — `:co-accessed`, `:projects-to`, `:relates` — is ~76% of
   the live KG and is machine co-occurrence, not assertion; letting it expand
   means one coincidence off a vanilla hit promotes an unrelated entry into the
   user's results. Callers who want the full graph pass
   `{:tiers #{:curated :derived :statistical}}` to the 4-arity.

   ## Reload-safety

   `defprotocol` is not idempotent — re-evaluating drops extender records.
   Guard with a `defonce`-flag, same trick used in hive-mcp.protocols.memory.
   Consequence: the 4-arity `mem-window` only materialises in a JVM started
   after this change — a running JVM needs a full restart, not a file reload."
  (:require [clojure.string]
            [hive-dsl.result :refer [rescue]]
            [hive-knowledge.graph.edge-tiers :as et]
            [clojure.set]
            [malli.core :as m]))

(defonce ^:private -ikgmem-defined? (atom false))

(when (compare-and-set! -ikgmem-defined? false true)
  (defprotocol IKGMem
    "Read-only memory+KG facade. Logic-search depends on this; concrete
     KG/memory backends extend it via defrecord or extend-protocol."

    (mem-tags-of [this id]
      "Return the set of tag strings attached to entry `id`. Returns #{}
       (not nil) when the entry is unknown — keeps goal vocabulary total.")

    (mem-edges-from [this id relation]
      "Return a seq of {:to target-id :relation kw} maps for outgoing edges
       of the given relation. `relation = nil` returns all relations.
       Returns () when the entry has no outgoing edges.")

    (mem-edges-to [this id relation]
      "Return a seq of {:from source-id :relation kw} maps for incoming
       edges. Mirror of mem-edges-from. Returns () when none.")

    (mem-meta [this id]
      "Return a small metadata map: {:type :scope :created}. nil if
       unknown. Logic-search uses this for type-of and scope-of goals
       — full entry payload lives elsewhere.")

    (mem-window [this seed-ids depth] [this seed-ids depth opts]
      "Return the collection of ids reachable from any seed-id in `depth`
       structural-edge hops. Bounded — implementations MUST cap traversal
       at depth ≤ 3 to keep hydration cheap. Used by logic-search to
       size the ground-fact universe before run*.

       opts:
         :tiers — set of edge provenance tiers to walk. Default
                  `edge-tiers/default-expansion-tiers` = #{:curated :derived},
                  i.e. the statistical tier is NOT followed. Pass
                  #{:curated :derived :statistical} for the full graph.

       The 3-arity is the gated default; it is not a 'walk everything' call.")))

;; =============================================================================
;; In-memory impl — test double + scaffolding for trifecta
;; =============================================================================

(defrecord InMemKGMem [tags edges meta]
  IKGMem
  (mem-tags-of [_ id]
    (or (get tags id) #{}))

  (mem-edges-from [_ id relation]
    (cond->> (get-in edges [:out id] [])
      relation (filter #(= relation (:relation %)))))

  (mem-edges-to [_ id relation]
    (cond->> (get-in edges [:in id] [])
      relation (filter #(= relation (:relation %)))))

  (mem-meta [_ id]
    (get meta id))

  (mem-window [this seed-ids depth]
    (mem-window this seed-ids depth nil))

  (mem-window [this seed-ids depth {:keys [tiers]}]
    ;; The BFS keeps each edge's provenance instead of mapping straight to
    ;; :to/:from — discarding it is what let a co-access coincidence expand.
    (let [tiers (or tiers et/default-expansion-tiers)]
      (loop [frontier (set seed-ids)
             seen     (set seed-ids)
             d        (min (or depth 1) 3)]
        (if (or (zero? d) (empty? frontier))
          seen
          (let [next-ids (into #{}
                               (mapcat
                                (fn [id]
                                  (concat
                                    (->> (mem-edges-from this id nil)
                                         (filter #(et/expansion-edge? % tiers))
                                         (map :to))
                                    (->> (mem-edges-to this id nil)
                                         (filter #(et/expansion-edge? % tiers))
                                         (map :from)))))
                               frontier)
                novel    (clojure.set/difference next-ids seen)]
            (recur novel (clojure.set/union seen novel) (dec d))))))))

(defn ->in-mem
  "Build an InMemKGMem from a flat fact-map shape used by tests:
     {:tags  {id #{tag ...} ...}
      :edges [{:from a :to b :relation :refines :source-type :manual} ...]
      :meta  {id {:type t :scope s :created ts} ...}}

   `:source-type` is optional and carried through verbatim — it is the
   provenance field `memory.suppression` gates :contradicts on.

   Edges are indexed both directions so :out / :in lookups are O(1)."
  [{:keys [tags edges meta]
    :or   {tags {} edges [] meta {}}}]
  (let [out-idx (reduce (fn [acc {:keys [from to relation source-type]}]
                          (update-in acc [:out from] (fnil conj [])
                                     {:to to :relation relation
                                      :source-type source-type}))
                        {} edges)
        in-idx  (reduce (fn [acc {:keys [from to relation source-type]}]
                          (update-in acc [:in to] (fnil conj [])
                                     {:from from :relation relation
                                      :source-type source-type}))
                        {} edges)]
    (->InMemKGMem tags
                  (merge-with merge out-idx in-idx)
                  meta)))

;; =============================================================================
;; Active-store registry (DIP injection point)
;; =============================================================================
;;
;; `*kgmem*` is the dynvar logic-search reads when no explicit IKGMem is
;; passed. Production wiring sets it in addon init from the Datahike adapter;
;; tests bind it to an InMemKGMem fixture.

(def ^:dynamic *kgmem*
  "Default IKGMem instance used by logic-search when no explicit store
   is passed. nil = unset (logic-search must throw / vanilla pass-through)."
  nil)

(defn set-default!
  "Register the default IKGMem. Called from addon init in production."
  [kgmem]
  {:pre [(satisfies? IKGMem kgmem)]}
  (alter-var-root #'*kgmem* (constantly kgmem))
  kgmem)

(defn get-default
  "Return the active default IKGMem, or nil if unset."
  []
  *kgmem*)

(defn install-default!
  "Resolve hive-knowledge.memory.config/MemoryConfig and install the
   matching IKGMem adapter as the default *kgmem*. Called from addon
   init.clj as a single post-init hook — replaces a hardcoded adapter
   symbol with hive-di-driven dispatch, so swapping :kgmem-impl is an
   env knob, not a code edit.

   Supported impls (extend by adding a case clause + adapter ns):
     :datahike → hive-knowledge.memory.kgmem-datahike/install!
     :inmem    → empty InMemKGMem (no-deps fallback for envs without
                 hive-mcp on the classpath)

   Idempotent — safe to call multiple times.

   Resolution failures (env coercion, disallowed enum, missing config ns)
   are logged at warn and leave *kgmem* untouched. Logic-search degrades
   to vanilla pass-through in that case (the stage already guards on
   nil *kgmem* and the HIVE_LOGIC_SEARCH flag)."
  []
  (let [warn      (rescue nil
                    (requiring-resolve 'taoensso.timbre/warn))
        resolve!  (try (requiring-resolve 'hive-knowledge.memory.config/resolve-memory-config)
                       (catch Exception e
                         (when warn
                           (warn "kgmem install-default!: config ns missing —" (ex-message e)))
                         nil))
        result    (when resolve! (resolve!))
        ok?       (and (map? result) (contains? result :ok))
        impl      (when ok? (:kgmem-impl (:ok result)))]
    (cond
      (nil? resolve!) nil

      (not ok?)
      (when warn (warn "kgmem install-default!: config resolution failed —" (pr-str result)))

      :else
      (case impl
        :datahike (when-let [install (requiring-resolve 'hive-knowledge.memory.kgmem-datahike/install!)]
                    (install))
        :inmem    (set-default! (->in-mem {}))
        (throw (ex-info "Unknown :kgmem-impl" {:impl impl}))))))

(def KGMem
  "Any value extending IKGMem (the in-memory double or a production adapter).
   Generates as an empty InMemKGMem."
  [:fn {:error/message "should satisfy hive-knowledge.memory.kgmem/IKGMem"
        :gen/schema    :nil
        :gen/fmap      (fn [_] (->in-mem {}))}
   (fn [x] (satisfies? IKGMem x))])

(def FactEdge
  "One edge of the ->in-mem fact map. :source-type is optional provenance."
  [:map
   [:from :any]
   [:to :any]
   [:relation [:maybe :keyword]]
   [:source-type {:optional true} [:maybe :keyword]]])

(def FactMap
  "The flat fact-map ->in-mem accepts. Every key is optional (defaults empty)."
  [:maybe
   [:map
    [:tags  {:optional true} [:map-of :any [:set :string]]]
    [:edges {:optional true} [:sequential FactEdge]]
    [:meta  {:optional true} [:map-of :any [:maybe [:map-of :keyword :any]]]]]])

(m/=> ->in-mem [:=> [:cat FactMap] KGMem])

(m/=> set-default! [:=> [:cat KGMem] KGMem])

(m/=> get-default [:=> [:cat] [:maybe KGMem]])

(m/=> install-default! [:=> [:cat] [:maybe KGMem]])
