;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.memory.relations
  "core.logic relations driven by IKGMem.

   ## DIP

   These relations close over an `IKGMem` instance — they NEVER call into
   Datahike, Datalevin, IMemoryStore, or any concrete backend. The whole
   point: if `core.logic` ever needs to ground a fact, it asks IKGMem.

   ## ISP

   We expose a small, focused vocabulary suitable for goal composition:
     - `tag-of      kgmem id-or-lvar tag-or-lvar`
     - `kg-edge     kgmem from-or-lvar to-or-lvar relation-or-lvar`
     - `type-of     kgmem id-or-lvar type-kw-or-lvar`
     - `scope-of    kgmem id-or-lvar scope-or-lvar`

   Each relation is implemented as a `pldb`-style projecting goal — given
   a partial pattern, it enumerates the matching ground facts via IKGMem.

   ## Implementation note

   core.logic is most ergonomic when ground facts are pre-loaded into a
   `pldb`. Memory search would re-load on every query, which is wasteful.
   Instead, each relation calls into IKGMem on demand using
   `clojure.core.logic/project` to peek at a unified id, then unifies
   the projected results.

   This is the standard \"impure goal\" pattern from the core.logic
   cookbook — pragmatic for a backend-driven knowledge graph."
  (:require [clojure.core.logic :as l]
            [hive-knowledge.memory.kgmem :as kgmem]
            [hive-knowledge.memory.suppression :as sup]
            [malli.core :as m]))

;; =============================================================================
;; Helpers
;; =============================================================================

(defn in-coll
  "Goal: v unifies with some element of coll (a realized clojure coll).
   Public — logic-search composes it before chaining tag/edge goals so
   that subsequent goals see a ground id."
  [v coll]
  (if (empty? coll)
    l/fail
    (l/conde
     [(l/== v (first coll))]
     [(in-coll v (rest coll))])))

;; =============================================================================
;; Relations
;; =============================================================================

(defn tag-of
  "Goal: entry `id` carries `tag`.

   Modes:
     id ground, tag fresh   → enumerate id's tags
     id fresh,  tag ground  → enumerate ids carrying tag (NB: needs id-universe;
                              caller must constrain id via type-of/scope-of/etc.
                              first, otherwise this falls through fail)
     both ground            → confirm membership

   `id-universe` is an optional already-narrowed seq of candidate ids that
   bounds the fresh-id mode. When nil, fresh-id mode fails — forcing the
   caller to bind id first via window/membero."
  ([kgmem id tag]
   (tag-of kgmem id tag nil))
  ([kgmem id tag id-universe]
   (l/conda
    ;; id ground → look up its tags
    [(l/nonlvaro id)
     (l/project [id]
                (in-coll tag (kgmem/mem-tags-of kgmem id)))]
    ;; id fresh + universe given → walk universe
    [(l/== true (boolean id-universe))
     (l/project [id-universe]
                (l/fresh [candidate]
                         (in-coll candidate id-universe)
                         (l/project [candidate]
                                    (l/== id candidate)
                                    (in-coll tag (kgmem/mem-tags-of kgmem candidate)))))]
    ;; otherwise unconstrained — fail
    [l/fail])))

(defn kg-edge
  "Goal: structural KG edge from `from` to `to` with `relation`.
   `relation` may be ground (filter) or fresh (enumerate)."
  [kgmem from to relation]
  (l/conda
   ;; from ground → enumerate outgoing
   [(l/nonlvaro from)
    (l/project [from]
               (l/fresh [edge to-id rel]
                        (in-coll edge (kgmem/mem-edges-from kgmem from nil))
                        (l/project [edge]
                                   (l/== to-id  (:to       edge))
                                   (l/== rel    (:relation edge))
                                   (l/== to     to-id)
                                   (l/== relation rel))))]
   ;; to ground → enumerate incoming
   [(l/nonlvaro to)
    (l/project [to]
               (l/fresh [edge from-id rel]
                        (in-coll edge (kgmem/mem-edges-to kgmem to nil))
                        (l/project [edge]
                                   (l/== from-id (:from     edge))
                                   (l/== rel     (:relation edge))
                                   (l/== from    from-id)
                                   (l/== relation rel))))]
   ;; both fresh — unconstrained — fail
   [l/fail]))

(defn type-of
  "Goal: entry `id` has `type`. Requires id ground."
  [kgmem id type]
  (l/conda
   [(l/nonlvaro id)
    (l/project [id]
               (let [m (kgmem/mem-meta kgmem id)]
                 (if m
                   (l/== type (:type m))
                   l/fail)))]
   [l/fail]))

(defn scope-of
  "Goal: entry `id` lives in `scope`. Requires id ground."
  [kgmem id scope]
  (l/conda
   [(l/nonlvaro id)
    (l/project [id]
               (let [m (kgmem/mem-meta kgmem id)]
                 (if m
                   (l/== scope (:scope m))
                   l/fail)))]
   [l/fail]))

;; =============================================================================
;; Convenience compound goals
;; =============================================================================

(defn refines*
  "Goal: id refines hub. Sugar for `(kg-edge kgmem id hub :refines)`."
  [kgmem hub id]
  (kg-edge kgmem id hub :refines))

(defn applies-to*
  [kgmem hub id]
  (kg-edge kgmem id hub :applies-to))

(defn implements*
  [kgmem hub id]
  (kg-edge kgmem id hub :implements))

(defn tag-any
  "Goal: id carries any of `tags`. Requires id-universe (caller must
   bind id before composing this — typical usage: chain after a
   `(in-coll id window-ids)` goal)."
  [kgmem tags id-universe id]
  (l/fresh [t]
           (in-coll t tags)
           (tag-of kgmem id t id-universe)))

;; =============================================================================
;; Supersession
;; =============================================================================

(defn superseded*
  "Goal: `id` is superseded — some node holds a :supersedes edge INTO it.

   Edge direction is load-bearing: an edge runs newer --:supersedes--> older,
   so the superseded node is the edge's TARGET, never its source."
  [kgmem id]
  (l/fresh [newer]
           (kg-edge kgmem newer id :supersedes)))

(defn not-superseded*
  "Goal: nothing supersedes `id`. Requires `id` ground — compose it after a goal
   that binds it, e.g. `(in-coll id window-ids)`."
  [kgmem id]
  (l/conda
   [(l/nonlvaro id)
    (l/project [id]
               (if (some #(= :supersedes (:relation %))
                         (kgmem/mem-edges-to kgmem id nil))
                 l/fail
                 l/succeed))]
   [l/fail]))

(defn not-suppressed*
  "Goal: `id` survives the negative-edge boundary — nothing supersedes it, and
   (only under `:strict-contradictions?`) no truth-reconciler contradicts it.

   Delegates to `memory.suppression` so the logic goal and the smart-search
   exit filter cannot drift into two different definitions of 'negative edge'.
   Requires `id` ground."
  ([kgmem id] (not-suppressed* kgmem id nil))
  ([kgmem id opts]
   (l/conda
    [(l/nonlvaro id)
     (l/project [id]
                (if (sup/suppressed? kgmem id opts)
                  l/fail
                  l/succeed))]
    [l/fail])))

;; Every relation returns a core.logic GOAL (a fn of a substitution), never a
;; result. Logic-variable positions accept a ground value OR an lvar, hence :any.

(def Goal
  "A core.logic goal."
  fn?)

(def Coll
  "A realized collection a goal enumerates (a window vector or a tag set)."
  [:maybe [:or [:sequential :any] [:set :any]]])

(m/=> in-coll [:=> [:cat :any Coll] Goal])

(m/=> tag-of
      [:function
       [:=> [:cat kgmem/KGMem :any :any] Goal]
       [:=> [:cat kgmem/KGMem :any :any Coll] Goal]])

(m/=> kg-edge [:=> [:cat kgmem/KGMem :any :any :any] Goal])

(m/=> type-of [:=> [:cat kgmem/KGMem :any :any] Goal])

(m/=> scope-of [:=> [:cat kgmem/KGMem :any :any] Goal])

(m/=> refines* [:=> [:cat kgmem/KGMem :any :any] Goal])

(m/=> applies-to* [:=> [:cat kgmem/KGMem :any :any] Goal])

(m/=> implements* [:=> [:cat kgmem/KGMem :any :any] Goal])

(m/=> tag-any [:=> [:cat kgmem/KGMem Coll Coll :any] Goal])

(m/=> superseded* [:=> [:cat kgmem/KGMem :any] Goal])

(m/=> not-superseded* [:=> [:cat kgmem/KGMem :any] Goal])

(m/=> not-suppressed*
      [:function
       [:=> [:cat kgmem/KGMem :any] Goal]
       [:=> [:cat kgmem/KGMem :any [:maybe [:map-of :keyword :any]]] Goal]])
