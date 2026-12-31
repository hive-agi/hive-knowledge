;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.catchup.enrichment
  "Catchup enrichment facade (IP).

   Thin orchestrator that coordinates:
   - KG traversal (kg-traversal ns) — enrich entries with KG relations
   - KG insights (insights ns) — assemble high-level insights summary
   - LLM synthesis (crystal.synthesis ns) — situational awareness briefing
   - Piggyback delivery — enqueue results for incremental drain

   Registered via IAddon extension registry with opaque keys.

   Design: Facade owns side effects (futures, piggyback enqueue).
   Domain modules are pure or boundary-only."
  (:require [hive-dsl.result :refer [rescue on-error]]
            [hive-knowledge.catchup.kg-traversal :as kg-traversal]
            [hive-knowledge.catchup.insights :as insights]
            [hive-knowledge.catchup.resolve :as resolve]
            [hive-knowledge.catchup.piggyback :as piggyback]
            [hive-knowledge.memory.kgmem :as kgmem]
            [hive-knowledge.memory.suppression :as sup]
            [taoensso.timbre :as log]
            [hive-knowledge.catchup.enrichment-cache :as ecache]
            [hive-knowledge.host.cloak :as llm-policy]
            [malli.core :as m]))

;; =============================================================================
;; Synthesis Bridge
;; =============================================================================

(defn- host-synthesize
  "The host's catchup synthesis (crystal.synthesis/synthesize-catchup over
   host-synthesis-deps, which asks the enclave LLM gate), or nil when it is
   not on the classpath."
  []
  (resolve/try-resolve-sym 'hive-knowledge.crystal.synthesis/synthesize-catchup))

(defn- try-catchup-synthesis
  "Attempt LLM synthesis of the catchup context through `synthesize-fn`
   ((fn [memory-state]) -> result, nil = the host's). Non-fatal. nil when the
   synthesis fails or the enclave LLM policy skipped it: the synthesis asks the
   gate with the very entries it would send, and on :skip calls no provider,
   so the catchup delivers only its non-derived blocks."
  [synthesize-fn
   {:keys [axioms decisions-raw conventions-raw sessions-raw sessions] :as _params}
   expiring-entries]
  (try
    (when-let [synthesize-fn (or synthesize-fn (host-synthesize))]
      (let [res (synthesize-fn {:axioms (or axioms [])
                                :decisions (or decisions-raw [])
                                :conventions (or conventions-raw [])
                                :sessions (or sessions-raw sessions [])
                                :expiring (or expiring-entries [])})]
        (if (:skipped res)
          (do (log/info "catchup-enrich: synthesis skipped by enclave llm policy")
              nil)
          res)))
    (catch Exception e
      (log/warn "catchup-synthesis failed:" (.getMessage e))
      nil)))

;; =============================================================================
;; Orchestration (owns side effects)
;; =============================================================================

(defn- scope-tagged?
  "True when `tag` is a scope:project:* workspace tag."
  [tag]
  (.startsWith ^String (str tag) "scope:project:"))

(defn- entry-in-scope?
  "True when `entry` is visible from `scope-tags`. An entry with a scope:project:*
   tag must intersect `scope-tags`; an entry with no scope:project:* tag passes."
  [scope-tags entry]
  (let [tags (:tags entry)]
    (or (not (some scope-tagged? tags))
        (boolean (some (set scope-tags) tags)))))

(defn- hcr-scope-tags
  "Full HCR scope-tag set (self + ancestors + descendants + global) for
   `project-id`; nil for a global/unscoped project-id."
  [project-id]
  (when (and project-id (not= project-id "global"))
    (rescue nil
      (when-let [f (resolve/try-resolve-sym 'hive-mcp.knowledge-graph.scope/full-hierarchy-scope-tags)]
        (not-empty (f project-id))))))

(defn- gate-entries
  "Keep only entries within the visible HCR hierarchy. nil/empty scope-tags → identity."
  [scope-tags entries]
  (if (seq scope-tags) (filterv #(entry-in-scope? scope-tags %) entries) (vec entries)))

(defn context-row
  "Project an enriched entry to one INDEX row of the CONTEXT block.

   Keeps `:id`, `:T` and the `:P` preview, and degrades `:kg` from full edge
   ID LISTS to per-relation COUNTS.

   The lists are the bulk of the block and the least useful part of it inline:
   a row already carries `:id`, so every edge is one `kg traverse :start_node`
   away, and an id repeated inside a neighbour list is a byte paid on every
   remaining turn of the session to say something the graph can answer on
   demand. Counts keep the signal that matters at index time, which is whether
   an entry is connected and how densely, and that is what makes this a
   lossless-by-reference shrink rather than a summary: nothing here replaces
   information with a paraphrase of it.
   Measured at 43% smaller on a row copied from a live response.

   A `:kg` value that is not a map is passed through UNCHANGED rather than
   dropped. Dropping would be the cheaper byte and the worse failure: an
   unrecognised shape is a signal that this projection is out of date, and
   silently discarding it hides that from whoever reads the block."
  [entry]
  (let [row (select-keys entry [:id :T :P])
        kg  (:kg entry)]
    (cond
      (map? kg) (let [counted (reduce-kv (fn [m rel v]
                                           (assoc m rel (if (coll? v) (count v) v)))
                                         {} kg)]
                  (cond-> row (seq counted) (assoc :kg counted)))
      (some? kg) (assoc row :kg kg)
      :else row)))

(defn- fast-blocks
  "Phases 0 and 1: supersedes suppression, HCR scope gating, KG enrichment of
   decisions + conventions, KG insights + synthetic patterns. Returns the
   categorized block map, possibly empty. No piggyback side effects."
  [{:keys [project-id sessions] :as params}]
  (let [scope-tags  (hcr-scope-tags project-id)
        raw-by-id   (into {} (map (juxt :id identity))
                          (concat (:decisions-raw params)
                                  (:conventions-raw params)
                                  (:sessions-raw params)))
        scope-meta  (fn [entries]
                      (if scope-tags
                        (filterv #(entry-in-scope? scope-tags (get raw-by-id (:id %) %)) entries)
                        (vec entries)))

        ;; Phase 0: negative-edge suppression. A decision/convention that a
        ;; newer one supersedes is retracted. It must not ride the piggyback
        ;; into the agent's context, where it reads as current doctrine.
        ;; extract-kg-relations still ANNOTATES survivors with :superseded-by /
        ;; :contradicts; that is reporting, and stays.
        store       (kgmem/get-default)
        decisions   (scope-meta (sup/suppress-entries store (:decisions params)))
        conventions (scope-meta (sup/suppress-entries store (:conventions params)))
        sessions    (scope-meta (or sessions []))

        ;; Phase 1: Fast KG enrichment + synthetic nodes (parallel)
        f-enrich-dec  (future (kg-traversal/enrich-entries-with-kg decisions))
        f-enrich-conv (future (kg-traversal/enrich-entries-with-kg conventions))
        f-synthetics  (future (insights/get-synthetic-nodes-summary project-id))

        {dec-entries :entries}  (deref f-enrich-dec 10000 {:entries decisions})
        {conv-entries :entries} (deref f-enrich-conv 10000 {:entries conventions})
        raw-insights (insights/gather-kg-insights (or dec-entries decisions)
                                                   (or conv-entries conventions)
                                                   sessions project-id)
        kg-insights (let [ki (insights/enrich-kg-insights raw-insights)]
                      (cond-> ki
                        (seq (:related-decisions ki))
                        (update :related-decisions #(gate-entries scope-tags %))
                        (seq (:session-derived ki))
                        (update :session-derived #(gate-entries scope-tags %))))
        synthetics (deref f-synthetics 5000 nil)
        kg-insights-with-patterns (cond-> kg-insights
                                    synthetics (assoc :emergent-patterns synthetics))]
    (cond-> {}
      (seq kg-insights-with-patterns)
      (assoc :kg-insights (pr-str kg-insights-with-patterns))
      (or (seq (or dec-entries decisions))
          (seq (or conv-entries conventions)))
      (assoc :context (pr-str {:decisions (mapv context-row
                                                (or dec-entries decisions))
                               :conventions (mapv context-row
                                                  (or conv-entries conventions))})))))

(defn synthesis-block
  "Phase 2: LLM synthesis over the scope-gated raw entries. nil when the
   synthesis is unavailable, fails, or the enclave LLM policy skipped it.
   `deps` may carry :synthesize-fn ((fn [memory-state]) -> result; default
   the host's crystal.synthesis/synthesize-catchup, which asks the gate)."
  ([params] (synthesis-block nil params))
  ([deps {:keys [project-id] :as params}]
   (let [scope-tags (hcr-scope-tags project-id)
         params     (assoc params
                           :decisions-raw   (gate-entries scope-tags (:decisions-raw params))
                           :conventions-raw (gate-entries scope-tags (:conventions-raw params))
                           :sessions-raw    (gate-entries scope-tags (:sessions-raw params)))]
     (try-catchup-synthesis (:synthesize-fn deps) params nil))))

(def ^:private loopback-probe
  "The most permissive provider: a gate that refuses it refuses every one."
  {:type :ollama :url "http://localhost"})

(defn- synthesis-entries
  "The entries the catchup synthesis would send, for the gate."
  [params]
  (vec (mapcat #(get params %) [:axioms :decisions-raw :conventions-raw :sessions-raw])))

(defn- open-policy?
  "True when every policy governing a permit is :any (or unset): only a
   synthesis derived under such a policy may be shared through the cache."
  [permit-result]
  (every? #(or (nil? %) (= :any %)) (:policies permit-result)))

(defn synthesis-through-cache
  "The catchup synthesis block for the call in flight. The enclave LLM gate
   (`deps` :gate, default the process gate) is asked BEFORE the cache: on
   :skip nothing is returned, cached or not. A synthesis derived under a
   policy other than :any is computed afresh and never cached; an open one
   is cached under the fingerprint plus the gate's governing enclaves, entry
   enclaves and decision, so a hit is only ever served to a caller the gate
   sees exactly as it saw the caller that computed it."
  [deps {:keys [project-id] :as params} fp]
  (let [gate (or (:gate deps) (llm-policy/current-gate))
        pre  (llm-policy/permit gate (synthesis-entries params) loopback-probe)]
    (cond
      (not= :allow (:decision pre))
      (do (log/info "catchup-enrich: synthesis skipped by enclave llm policy") nil)

      (open-policy? pre)
      (ecache/through "catchup-synthesis" project-id
                      (str fp "|" (pr-str {:governing (vec (sort (:governing pre)))
                                           :enclaves  (vec (sort (:enclaves pre)))
                                           :decision  (:decision pre)}))
                      #(synthesis-block deps params))

      :else
      (synthesis-block deps params))))

(defn- enqueue-blocks!
  "Enqueue enrichment BLOCKS-MAP for RAW-CALLER-ID through `enqueue-fn`,
   carrying the private flag when PRIVATE?. `enqueue-fn` defaults to
   `piggyback/enqueue!` (this addon's own channel; it is NOT hive-mcp's
   memory-piggyback, and hive-knowledge never requires hive-mcp).

   The opts arity is PROBED, not assumed: a target that only has the older
   (caller-id, blocks) arity is called that way rather than dropping the
   delivery, so an addon built against an older channel still ships its
   blocks."
  ([raw-caller-id blocks-map private?]
   (enqueue-blocks! piggyback/enqueue! raw-caller-id blocks-map private?))
  ([enqueue-fn raw-caller-id blocks-map private?]
   (if private?
     (try (enqueue-fn raw-caller-id blocks-map {:private? true})
          (catch clojure.lang.ArityException _
            (enqueue-fn raw-caller-id blocks-map)))
     (enqueue-fn raw-caller-id blocks-map))))

(defn- catchup-enrich*
  "Synchronous enrichment core. Fast KG blocks enqueue as soon as they are
   ready (~1-2s); the LLM synthesis enqueues when it lands (~10-15s).

   The fast blocks are memoized per (project-id, input fingerprint) through
   `enrichment-cache/through`; the synthesis through
   `synthesis-through-cache`, which asks the enclave LLM gate first and keys
   on its verdict. Every caller still receives its own piggyback delivery.

   A PRIVATE call (`:private? true` in params) memoizes NOTHING: both caches
   are process-global and keyed by (project-id, fingerprint) alone, so a
   private caller's decrypted blocks would be served to a later non-private
   caller with the same fingerprint. The fast blocks are computed directly
   (no `enrichment-cache/through`) and the synthesis directly (no
   `synthesis-through-cache`); the enclave LLM gate is still asked, inside
   `synthesis-block`, so a private synthesis still respects the policy. The
   piggyback enqueue carries `:private? true`, so the buffer is never handed
   to another caller.

   The synthesis step (gate and provider call) runs on another thread inside
   the caller's bindings (future-call of a bound-fn), so the gate sees the
   caller's request context. When the gate skips, no synthesis block is
   enqueued; the fast KG blocks (ids, counts, edges) still are.

   `deps` (all optional): :gate, :synthesize-fn (see synthesis-block),
   :fast-blocks-fn ((fn [params]) -> block map; default fast-blocks),
   :enqueue-fn ((fn [caller-id blocks-map opts]) -> any; default
   piggyback/enqueue!, the channel whose opts arity carries :private?).

   Session-scoped: uses raw caller-id for piggyback buffer key (no project
   dimension) to align with routes.clj drain wrappers."
  ([params] (catchup-enrich* nil params))
  ([deps {:keys [project-id caller-id private?] :as params}]
   (let [raw-caller-id (or caller-id "coordinator")
         enqueue-fn    (or (:enqueue-fn deps) piggyback/enqueue!)
         private?      (boolean private?)
         ;; N4: a private run with no caller id of its own would buffer under
         ;; the shared "coordinator" key, where the next no-id caller drains
         ;; it. Same guard as hive-mcp catchup's enqueue-piggyback!.
         shared-key?   (and private? (= "coordinator" raw-caller-id))
         fp            (ecache/fingerprint params)
         fast-fn       (or (:fast-blocks-fn deps) fast-blocks)
         f-synthesis   (future-call
                        (bound-fn []
                          (if private?
                            (synthesis-block deps params)
                            (synthesis-through-cache deps params fp))))
         fast          (if private?
                         (fast-fn params)
                         (ecache/through "catchup-fast-blocks" project-id fp
                                         #(fast-fn params)))]
     (when (and (seq fast) (not shared-key?))
       (rescue nil (enqueue-blocks! enqueue-fn raw-caller-id fast private?)))

     ;; Enqueue slow synthesis separately when it arrives
     (when-let [synthesis (deref f-synthesis 15000 nil)]
       (when-not shared-key?
         (rescue nil (enqueue-blocks! enqueue-fn raw-caller-id {:synthesis synthesis} private?)))))))

(defn catchup-enrich
  "Main entry point registered via IAddon extension registry.
   Fire-and-forget: launches enrichment on a background thread and
   returns nil immediately. Caller is never blocked.

   Enrichment (KG traversals + LLM synthesis) enqueues categorized
   blocks into catchup-piggyback channel when done. Blocks drain via
   ---SYNTHESIS---, ---KG-INSIGHTS---, ---CONTEXT--- on subsequent
   tool calls (avoids self-consumption on the catchup response itself)."
  [params]
  (future
    (on-error (fn [{:keys [message form]}]
                (log/error "catchup-enrich: fire-and-forget failed:" message {:form form}))
              (rescue {} (catchup-enrich* params))))
  nil)

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private Row
  [:map
   [:id {:optional true} [:string {:gen/elements ["d1" "d2"]}]]
   [:T {:optional true} [:string {:gen/elements ["decision" "convention"]}]]
   [:P {:optional true} :string]
   [:kg {:optional true}
    [:any {:gen/schema [:or [:map-of {:gen/max 2} [:enum :supersedes :depends-on]
                             [:vector {:gen/max 3} :string]]
                        :string]}]]])

(def ContextRow
  "One CONTEXT index row: id, type, preview, and :kg degraded to counts (a
   non-map :kg passes through unchanged)."
  [:map
   [:id {:optional true} :any]
   [:T {:optional true} :any]
   [:P {:optional true} :any]
   [:kg {:optional true} :any]])

(def ^:private Params [:map [:project-id {:optional true} [:maybe :string]]])

(m/=> context-row [:=> [:cat Row] ContextRow])
(m/=> synthesis-block
      [:function
       [:=> [:cat Params] [:maybe :map]]
       [:=> [:cat [:maybe [:map [:synthesize-fn {:optional true} ifn?]]] Params] [:maybe :map]]])
(m/=> synthesis-through-cache
      [:=> [:cat [:maybe [:map [:gate {:optional true} :any]
                          [:synthesize-fn {:optional true} ifn?]]]
            Params :string]
       [:maybe :map]])
;; Fire-and-forget: always nil, the work runs on a future.
(m/=> catchup-enrich [:=> [:cat Params] :nil])

;; =============================================================================
;; Re-exports (backward compatibility for init.clj registration)
;; =============================================================================

(defn enrich-entries-with-kg "Re-export: KG batch enrichment. See catchup.kg-traversal." [& args] (apply kg-traversal/enrich-entries-with-kg args))

(defn gather-kg-insights "Re-export: KG insights assembly. See catchup.insights." [& args] (apply insights/gather-kg-insights args))

(defn find-co-accessed-suggestions "Re-export: Co-access suggestions. See catchup.kg-traversal." [& args] (apply kg-traversal/find-co-accessed-suggestions args))

;; Contracts mirror the owners' m/=> (catchup.kg-traversal, catchup.insights)
;; with element schemas widened to :any: the owners' Entry/EntryMeta are private.
(m/=> enrich-entries-with-kg
      [:=> [:cat [:sequential :any]]
       [:map [:entries [:sequential :any]] [:kg-count nat-int?]
        [:warnings {:optional true} [:vector [:maybe :string]]]]])
(m/=> gather-kg-insights
      [:=> [:cat [:sequential :any] [:sequential :any] [:sequential :any] [:maybe :string]
            [:? [:maybe :map]]]
       [:map [:edge-count [:maybe :int]]]])
(m/=> find-co-accessed-suggestions
      [:=> [:cat [:maybe [:sequential :any]] [:maybe [:sequential :any]]]
       [:maybe [:vector [:map [:entry-id :any] [:confidence number?] [:co-access-count pos-int?]]]]])