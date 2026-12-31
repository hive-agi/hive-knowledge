;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.catchup.lens
  "Catchup relevance lens — a pure DATA descriptor that parameterizes which
   memory entries pierce / rank into the catchup piggyback, by ACTIVE WORK.

   Lives in hive-knowledge (the memory/KG/relevance layer), NOT hive-mcp core
   (an earlier design decision — core stays extremely contained). It is
   wired into catchup via the IAddon extension seam `:catchup/lens`; see
   `hive-knowledge.catchup.lens-addon`.

   The lens is a STRICT generalization of catchup relevance scoring:
   `identity-lens` reproduces the pre-lens 1.0/0.5/0.0 ladder, the axiom-only
   filter, and the hardcoded split-by-type caps byte-for-byte. So a lens that
   is absent / identity == today's behavior.

   Two signals feed a lens:
     - kanban inprogress ('doing') row tags  -> a default lens
       (via `from-inprogress-tags`, noise-stripped by relevance/topic-tags)
     - a persona's opaque :lens               -> composed OVER the default
       (via `compose`, persona wins on weights/caps)

   Pure — no IO, deterministic."
  (:require [clojure.set :as set]
            [hive-dsl.adt :as adt :refer [defadt]]
            [hive-knowledge.host.catchup :as rel]
            [malli.core :as m]))

;; =============================================================================
;; CatchupLens ADT — single data variant; identity-lens is the neutral element
;; =============================================================================

(defadt CatchupLens
  "Catchup relevance lens. One data variant; `identity-lens` is the neutral
   element, so the lens is a strict generalization of current behavior."
  [:lens/active {:priority-tags set?       ;; domain vocab union'd into relevance :vocabulary
                 :atlas-ids     set?       ;; memory ids that ALWAYS pierce (Tier-1 pins)
                 :atlas-tags    set?       ;; tags marking a Tier-1 atlas note
                 :weights       map?       ;; overlap-count -> score; replaces {2 1.0, 1 0.5, 0 0.0}
                 :caps          map?       ;; per-bucket trim caps for split-by-type
                 :scopes        vector?    ;; extra scope:project tags treated as pierce
                 :source        keyword?}]) ;; :identity | :kanban | :persona | :composite (provenance)

;; =============================================================================
;; Defaults — every value mirrors current catchup behavior so identity is exact
;; =============================================================================

(def default-weights
  "Overlap-count -> relevance score. Mirrors relevance/axiom-relevance's
   ladder (>=2 => 1.0, 1 => 0.5, 0 => 0.0) so identity-lens reproduces it."
  {2 1.0, 1 0.5, 0 0.0})

(def default-atlas-tags
  "Tags that mark a Tier-1 atlas note (pointer-of-pointers index).
   Matches the live precedent."
  #{"topic-pointer" "pointer-of-pointers" "library-pointer"})

(def default-caps
  "Per-bucket trim caps. Values == the hardcoded literals in
   hive-mcp bundle/split-by-type today, plus the new :atlas bucket."
  {:axioms 100 :principles 50 :priority-principles 50 :priority-conventions 50 :sessions 25
   :recent-wraps 10 :decisions 50 :conventions 50 :snippets 20
   :expiring 20 :atlas 12})

;; =============================================================================
;; Accessors — nil-safe; fall back to defaults so a partial/absent lens works
;; =============================================================================

(defn priority-tags [lens] (get lens :priority-tags #{}))
(defn atlas-ids      [lens] (get lens :atlas-ids #{}))
(defn atlas-tags     [lens] (get lens :atlas-tags default-atlas-tags))
(defn weights        [lens] (get lens :weights default-weights))
(defn scopes         [lens] (get lens :scopes []))
(defn lens-source    [lens] (get lens :source :identity))

(defn cap
  "Trim cap for bucket `k`. Falls back to the lens's own :caps, then to
   default-caps. nil-safe."
  [lens k]
  (get (get lens :caps default-caps) k (get default-caps k)))

;; =============================================================================
;; identity-lens — the neutral lens; absent/identity == today's behavior
;; =============================================================================

(def identity-lens
  "The neutral lens: reproduces pre-lens catchup behavior exactly. Validated
   at load time as a self-check that the schema and defaults agree."
  (adt/validate CatchupLens
                (catchup-lens :lens/active
                              {:priority-tags #{}
                               :atlas-ids     #{}
                               :atlas-tags    default-atlas-tags
                               :weights       default-weights
                               :caps          default-caps
                               :scopes        []
                               :source        :identity})))

;; =============================================================================
;; coerce / validate — boundary handling of opaque (persona-supplied) input
;; =============================================================================

(defn coerce
  "Coerce arbitrary input to a CatchupLens (total, never throws):
     nil            => identity-lens
     a CatchupLens  => passed through
     a plain map    => merged onto the identity defaults (partial lenses OK;
                       any stray :adt/* keys are stripped first)
     anything else  => identity-lens
   Boundary schema checking is a separate concern — see `validate`."
  [x]
  (cond
    (nil? x)          identity-lens
    (catchup-lens? x) x
    (map? x)          (catchup-lens :lens/active
                                    (merge (adt/adt-data identity-lens)
                                           (adt/adt-data x)))
    :else             identity-lens))

(defn validate
  "Boundary validation: throw ex-info if `lens` is not a well-formed
   CatchupLens; return it on success. Use at the args boundary where
   personas hand in opaque lens EDN."
  [lens]
  (adt/validate CatchupLens lens))

;; =============================================================================
;; compose — layer a persona lens OVER the kanban default
;; =============================================================================

(defn compose
  "Compose two lenses into one. Set fields (priority-tags / atlas-ids /
   atlas-tags) union ; map fields (weights / caps) merge with `over` winning ;
   scopes concat-distinct. Result :source is :composite. Used to layer a
   persona lens OVER the kanban default. Inputs are coerced first."
  [base over]
  (let [b (coerce base)
        o (coerce over)]
    (catchup-lens :lens/active
                  {:priority-tags (set/union (priority-tags b) (priority-tags o))
                   :atlas-ids     (set/union (atlas-ids b) (atlas-ids o))
                   :atlas-tags    (set/union (atlas-tags b) (atlas-tags o))
                   :weights       (merge (weights b) (weights o))
                   :caps          (merge (get b :caps default-caps)
                                         (get o :caps default-caps))
                   :scopes        (into [] (distinct (concat (scopes b) (scopes o))))
                   :source        :composite})))

;; =============================================================================
;; from-inprogress-tags — derive the default lens from active kanban work
;; =============================================================================

(defn from-inprogress-tags
  "Build the default lens from the kanban inprogress ('doing') rows' tags.
   `inprogress-tags` is a seq of per-card tag collections; the domain
   vocabulary is their noise-stripped union (relevance/topic-tags already
   drops 'doing' / 'kanban' / status + scope/agent markers). Empty domain
   => identity-lens, so 'no active work' == today's behavior."
  [inprogress-tags]
  (let [domain (rel/topic-tags (apply concat (or inprogress-tags [])))]
    (if (empty? domain)
      identity-lens
      (catchup-lens :lens/active
                    (merge (adt/adt-data identity-lens)
                           {:priority-tags domain
                            :source        :kanban})))))

;; =============================================================================
;; Contracts
;; =============================================================================

;; Mirrors the defadt field predicates (set? / map? / vector? / keyword?), so a
;; persona lens the ADT accepts is never rejected here. The :gen/schema hints
;; only keep generated values small and on the documented vocabulary.

(def ^:private Tag [:string {:gen/elements ["clojure" "fp" "carto" "topic-pointer" "library-pointer"]}])

(def ^:private TagSet [:set {:gen/schema [:set {:gen/max 3} Tag]} :any])

(def ^:private Weights
  "Overlap-count -> relevance score (see `default-weights`)."
  [:map-of {:gen/max 3} [:int {:min 0 :max 4}] [:double {:min 0.0 :max 1.0}]])

(def ^:private Caps
  "Bucket -> trim cap (see `default-caps`)."
  [:map-of {:gen/max 3} [:keyword {:gen/elements [:axioms :atlas :sessions :decisions]}]
   [:int {:min 0 :max 100}]])

(def LensFields
  "The lens fields with the ADT's field types, every one optional: a partial
   lens or a plain persona map. Accessors fall back to defaults for a missing
   field."
  [:map
   [:priority-tags {:optional true} TagSet]
   [:atlas-ids {:optional true} TagSet]
   [:atlas-tags {:optional true} TagSet]
   [:weights {:optional true} Weights]
   [:caps {:optional true} Caps]
   [:scopes {:optional true} [:vector {:gen/schema [:vector {:gen/max 3} Tag]} :any]]
   [:source {:optional true} [:keyword {:gen/elements [:identity :kanban :persona :composite]}]]])

(def Lens
  "A built CatchupLens: the :lens/active variant with every field present."
  [:map
   [:adt/variant [:= :lens/active]]
   [:adt/type [:= :CatchupLens]]
   [:priority-tags [:set :any]]
   [:atlas-ids [:set :any]]
   [:atlas-tags [:set :any]]
   [:weights [:map-of nat-int? number?]]
   [:caps [:map-of :keyword nat-int?]]
   [:scopes [:vector :any]]
   [:source :keyword]])

(def ^:private MaybeLens [:maybe LensFields])

(m/=> priority-tags [:=> [:cat MaybeLens] [:set :any]])
(m/=> atlas-ids [:=> [:cat MaybeLens] [:set :any]])
(m/=> atlas-tags [:=> [:cat MaybeLens] [:set :any]])
(m/=> weights [:=> [:cat MaybeLens] [:map-of nat-int? number?]])
(m/=> scopes [:=> [:cat MaybeLens] [:vector :any]])
(m/=> lens-source [:=> [:cat MaybeLens] :keyword])
(m/=> cap [:=> [:cat MaybeLens :keyword] [:maybe nat-int?]])
;; coerce is total: it accepts any value and never validates the merged
;; fields, so its output is only promised to be the :lens/active variant.
(m/=> coerce [:=> [:cat [:any {:gen/schema [:or MaybeLens :string :int :keyword]}]]
              [:map [:adt/variant [:= :lens/active]] [:adt/type [:= :CatchupLens]]]])
;; validate throws ex-info on anything that is not a CatchupLens (its
;; documented boundary behaviour); the contract describes the returning path.
(m/=> validate [:=> [:cat [:any {:gen/schema Lens}]] Lens])
(m/=> compose [:=> [:cat MaybeLens MaybeLens] Lens])
(m/=> from-inprogress-tags
      [:=> [:cat [:maybe [:sequential {:gen/max 3} [:sequential {:gen/max 3} Tag]]]] Lens])
