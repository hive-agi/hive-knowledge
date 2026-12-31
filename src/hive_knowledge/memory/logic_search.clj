;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.memory.logic-search
  "Goal-composition layer for memory search.

   ## DIP

   Depends on `hive-knowledge.memory.kgmem/IKGMem`. Never imports a
   concrete store. The IKGMem instance is either passed explicitly or
   read from the `kgmem/*kgmem*` dynvar.

   ## Pipeline contract

     candidate-ids  ← vanilla vector hits ∪ 1-hop KG neighbors  (bounded)
     window-ids     ← (kgmem/mem-window kgmem candidate-ids depth)
     hits           ← (run* [q] (search-goal kgmem spec window-ids q))

   The window narrows the universe so `(run*)` stays cheap. `search-goal`
   composes per-spec relations from `hive-knowledge.memory.relations`."
  (:require [clojure.core.logic :as l]
            [hive-knowledge.memory.kgmem :as kgmem]
            [hive-knowledge.memory.relations :as rel]
            [hive-dsl.result :as r]
            [taoensso.timbre :as log]
            [hive-knowledge.memory.search-tags :as search-tags]
            [malli.core :as m]
            [hive-knowledge.memory.kgmem-batch :as kb]))

;; =============================================================================
;; Goal composer
;; =============================================================================

(defn search-goal
  "Build a core.logic goal expressing the search spec.

   spec keys (all optional):
     :tags    — coll of tag strings; ids must carry at least one
     :hub     — id; ids must `:refines` the hub
     :type    — type keyword; ids must have this :type
     :scope   — scope keyword; ids must live in this :scope
     :include-superseded? — keep ids on the losing side of a negative edge
                            (default false — audit opt-in only)
     :strict-contradictions? — also drop ids a truth-reconciler :contradicts
                            (default false; see memory.suppression)

   `window-ids` is the narrowed candidate universe (from mem-window).
   `q` is the query lvar `(run* [q] ...)` will bind.

   Returns a goal that unifies q with each id satisfying the conjunction."
  [kgmem {:keys [tags hub type scope include-superseded? strict-contradictions?]}
   window-ids q]
  (l/all
    ;; Bind q to a window member first — gives subsequent goals a ground id.
    (rel/in-coll q window-ids)

    ;; Type filter (only fires when spec :type given)
    (if type
      (rel/type-of kgmem q type)
      l/succeed)

    ;; Scope filter
    (if scope
      (rel/scope-of kgmem q scope)
      l/succeed)

    ;; Hub filter
    (if hub
      (rel/refines* kgmem hub q)
      l/succeed)

    ;; Tag filter
    (if (seq tags)
      (rel/tag-any kgmem tags window-ids q)
      l/succeed)

    ;; Suppression filter — last, so it only probes ids the cheap filters kept.
    ;; Belt-and-braces: smart-search also suppresses at the merge boundary,
    ;; because this goal only governs ids the logic stage ADDS.
    (if include-superseded?
      l/succeed
      (rel/not-suppressed* kgmem q
                           {:strict-contradictions? strict-contradictions?}))))

;; =============================================================================
;; run* harness
;; =============================================================================

(def ^:const default-result-cap 100)
(def ^:const default-window-depth 1)

(defn search
  "Run a logic-search.

   Args:
     spec        — search spec map (see search-goal)
     opts        — {:kgmem :seed-ids :depth :limit :tiers}
       :kgmem    — IKGMem instance (default: kgmem/get-default)
       :seed-ids — coll of ids that anchor the candidate window
       :depth    — KG hops for window expansion (default 1, max 3)
       :limit    — max results (default 100)
       :tiers    — edge provenance tiers the window may follow. Default
                   #{:curated :derived} (see graph.edge-tiers). Pass
                   #{:curated :derived :statistical} to also expand along
                   co-access/projection edges — noisy, opt-in only.

   Window hydration: when the store extends `kgmem-batch/IKGMemBatch`, the
   whole window's tags+meta are fetched in ONE batched read before `run*`,
   so the per-id `tag-of`/`type-of`/`scope-of` goals never fan out one store
   call (one pool thread) per candidate. If that store's circuit is open the
   search fails fast with `:logic-search/store-unavailable` and touches
   nothing.

   Returns: hive-dsl.result
     {:ok ids}      on success — distinct id seq
     {:error ...}   if no IKGMem available, the store is down, or hydration fails

   Pure & total: no exceptions escape — pipeline failure surfaces as err
   so the railway pipeline can lower err → vanilla pass-through."
  [spec {:keys [kgmem seed-ids depth limit tiers]
         :or   {depth default-window-depth
                limit default-result-cap}}]
  (let [store (or kgmem (kgmem/get-default))]
    (cond
      (nil? store)
      (r/err :logic-search/no-kgmem
             {:hint "Pass :kgmem in opts or call kgmem/set-default! at init."})

      (empty? seed-ids)
      (r/ok [])

      :else
      (try
        (let [window-ids (vec (kgmem/mem-window store seed-ids depth
                                                (when tiers {:tiers tiers})))
              hydrated   (kb/prefetch store window-ids)]
          (if-not (r/ok? hydrated)
            (do (log/debug "logic-search: store unavailable, failing fast"
                           (dissoc hydrated :error))
                (r/err :logic-search/store-unavailable
                       {:cause (:reason hydrated) :spec spec}))
            (let [view (:ok hydrated)
                  ids  (l/run limit [q]
                              (search-goal view spec window-ids q))]
              (log/debug "logic-search:"
                         {:spec spec
                          :seeds (count seed-ids)
                          :window (count window-ids)
                          :tiers tiers
                          :hits (count ids)})
              (r/ok (vec (distinct ids))))))
        (catch Exception e
          (log/warn "logic-search threw, returning err:" (ex-message e))
          (r/err :logic-search/exception
                 {:cause (ex-message e) :spec spec}))))))

;; =============================================================================
;; Spec construction helpers
;; =============================================================================

(defn spec-from-query
  "Project a search-query string into a logic-search spec.
   Extracts :tags from query tokens via memory.search-tags/extract-search-tags.

   Future-shaped: the integration point where a richer parser
   (semantic keywords → spec keys) could plug in."
  [query]
  (let [tags (when query (search-tags/extract-search-tags query))]
    (cond-> {}
      (seq tags) (assoc :tags tags))))

(def SearchSpec
  "The logic-search spec. Every key optional; {} matches the whole window."
  [:maybe
   [:map
    [:tags {:optional true} [:maybe [:sequential :string]]]
    [:hub {:optional true} :any]
    [:type {:optional true} [:maybe :keyword]]
    [:scope {:optional true} :any]
    [:include-superseded? {:optional true} [:maybe :boolean]]
    [:strict-contradictions? {:optional true} [:maybe :boolean]]]])

(def SearchOpts
  "Options for `search`."
  [:map
   [:kgmem {:optional true} [:maybe kgmem/KGMem]]
   [:seed-ids {:optional true} [:maybe [:sequential :any]]]
   [:depth {:optional true} [:int {:min 0 :max 3}]]
   [:limit {:optional true} pos-int?]
   [:tiers {:optional true} [:maybe [:set [:enum :curated :derived :statistical]]]]])

(def SearchResult
  "hive-dsl.result: {:ok [id ...]} or a structured {:error kw ...}."
  [:or
   [:map [:ok [:vector :any]]]
   [:map [:error [:enum :logic-search/no-kgmem
                  :logic-search/store-unavailable
                  :logic-search/exception]]]])

(m/=> search-goal [:=> [:cat [:maybe kgmem/KGMem] SearchSpec [:sequential :any] :any] fn?])

(m/=> search [:=> [:cat SearchSpec SearchOpts] SearchResult])

(m/=> spec-from-query
      [:=> [:cat [:maybe :string]]
       [:map [:tags {:optional true} [:vector {:min 1 :max 15} :string]]]])
