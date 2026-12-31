;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.assay.arm-logic
  "core.logic relations over the ARM SPACE of an assay experiment.

   ## Ubiquitous language

     factor      — a keyword naming one knob of the harness
     level       — one value a factor may take
     domain      — {factor [level ...]}, the declared space
     arm         — {factor level}, one point of the domain (total over it)
     incumbent   — the arm currently promoted as default
     history     — arms already measured
     refutations — arms popper refuted; excluded by EXACT match only
     constraint  — domain rule as data:
                     {:constraint/when {f l ...} :constraint/then {f l ...}}
                       every arm matching :when must also match :then
                     {:constraint/forbid {f l ...}}
                       no arm may match this partial assignment

   ## Relations (goal constructors)

     armo               domain arm             arm ranges over the domain
     editso             domain incumbent edits edits is a partial map of moves off the incumbent
     valid-armo         constraints arm        arm violates no constraint
     within-budgeto     incumbent arm k        arm differs from incumbent in <= k factors
     not-refutedo       refutations arm        arm is not an exact refutation
     unexplored-factoro domain history factor  factor never varied across history

   Stratum: PURE. No store, no IO. The checks on a ground arm use the same
   `project` pattern as hive-knowledge.memory.relations."
  (:require [clojure.core.logic :as l]
            [hive-knowledge.memory.relations :as rel]
            [malli.core :as m]))

;; =============================================================================
;; Pure predicates (ground data)
;; =============================================================================

(defn matches?
  "True when `arm` agrees with every entry of the partial assignment `partial`."
  [arm partial]
  (every? (fn [[f lvl]] (= lvl (get arm f))) partial))

(defn satisfies-constraint?
  [arm {:constraint/keys [when then forbid]}]
  (cond
    forbid (not (matches? arm forbid))
    when   (or (not (matches? arm when)) (matches? arm then))
    :else  true))

(defn distance
  "Number of factors on which `a` and `b` differ (over the union of keys)."
  [a b]
  (count (filter #(not= (get a %) (get b %))
                 (distinct (concat (keys a) (keys b))))))

(defn varied-factors
  "Factors that take more than one level across `arms`."
  [arms]
  (set (for [f (distinct (mapcat keys arms))
             :when (< 1 (count (distinct (map #(get % f) arms))))]
         f)))

;; =============================================================================
;; Relations
;; =============================================================================

(defn armo
  "Goal: `arm` unifies with a total level map over `domain` {factor [level ...]}.
   Enumerates the cartesian product in the domain's factor order."
  [domain arm]
  (let [factors (vec (keys domain))
        vars    (vec (repeatedly (count factors) l/lvar))]
    (l/all
     (l/== arm (zipmap factors vars))
     (l/everyg (fn [i] (rel/in-coll (vars i) (vec (get domain (factors i)))))
               (range (count factors))))))

(defn alternatives
  "Levels of factor `f` in `domain` other than the one `incumbent` holds."
  [domain incumbent f]
  (vec (remove #(= % (get incumbent f)) (distinct (get domain f)))))

(defn editso
  "Goal: `assignment` is a PARTIAL level map over `domain` whose every entry
   moves a factor off the incumbent's level. A factor left out keeps the
   incumbent's level, or stays absent when the incumbent lacks it, so the
   overlay of `assignment` on a partial incumbent is never forced total.
   Its size is the edit distance of that overlay from the incumbent."
  [domain incumbent assignment]
  (let [factors (vec (keys domain))
        choices (vec (repeatedly (count factors) l/lvar))]
    (l/all
     (l/everyg (fn [i]
                 (rel/in-coll (choices i)
                              (into [::keep] (alternatives domain incumbent (factors i)))))
               (range (count factors)))
     (l/project [choices]
                (l/== assignment
                      (into {} (remove (fn [[_ v]] (= ::keep v)))
                            (map vector factors choices)))))))

(defn valid-armo
  "Goal: ground `arm` violates none of `constraints` (data, see ns doc)."
  [constraints arm]
  (l/project [arm]
             (if (every? #(satisfies-constraint? arm %) constraints)
               l/succeed
               l/fail)))

(defn within-budgeto
  "Goal: ground `arm` differs from `incumbent` in at most `k` factors.
   `k` is RRSI's annealed edit budget; nil means unbounded."
  [incumbent arm k]
  (l/project [arm]
             (if (or (nil? k) (<= (distance incumbent arm) k))
               l/succeed
               l/fail)))

(defn not-refutedo
  "Goal: ground `arm` is not an element of `refutations` (a set of arms).
   EXACT match only: a refutation says nothing about its supersets."
  [refutations arm]
  (let [refuted (set refutations)]
    (l/project [arm]
               (if (contains? refuted arm) l/fail l/succeed))))

(defn unexplored-factoro
  "Goal: `factor` is a factor of `domain` never varied across `history` (arms).
   With an empty history every factor is unexplored."
  [domain history factor]
  (let [varied (varied-factors history)]
    (rel/in-coll factor (vec (remove varied (keys domain))))))

;; =============================================================================
;; Composed goal
;; =============================================================================

(defn overlayo
  "Goal: `arm` is `incumbent` with the domain assignment `assignment` laid over
   it, so factors outside the domain keep the incumbent's levels."
  [incumbent assignment arm]
  (l/project [assignment]
             (l/== arm (merge incumbent assignment))))

(defn candidateo
  "Goal: `arm` is a candidate — the incumbent overlaid with a domain point,
   valid, within budget of the incumbent, not refuted, and not already
   measured (history nor incumbent).
   The domain point is a partial edit set (editso), so a partial incumbent
   is measured like hive-assay.proposer/enumerate: only factors moved off
   the incumbent count as edits."
  [{:keys [domain constraints incumbent budget refutations history]} arm]
  (let [seen (cond-> (set history) incumbent (conj incumbent))]
    (l/fresh [assignment]
     (editso domain incumbent assignment)
     (overlayo incumbent assignment arm)
     (valid-armo constraints arm)
     (if incumbent (within-budgeto incumbent arm budget) l/succeed)
     (not-refutedo refutations arm)
     (not-refutedo seen arm))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Arm
  "{factor level}: one point of the domain (or a partial assignment)."
  [:map-of :keyword :any])

(def Domain
  "{factor [level ...]}, the declared space."
  [:map-of :keyword [:sequential :any]])

(def Constraint
  [:or
   [:map [:constraint/forbid Arm]]
   [:map [:constraint/when Arm] [:constraint/then Arm]]])

(def Goal
  "A core.logic goal: substitution -> stream. The schema of every relation."
  [:fn {:gen/fmap (fn [_] l/succeed) :gen/schema :nil} ifn?])

(m/=> matches? [:=> [:cat Arm Arm] :boolean])
(m/=> satisfies-constraint? [:=> [:cat Arm [:maybe :map]] :boolean])
(m/=> distance [:=> [:cat Arm Arm] [:int {:min 0}]])
(m/=> varied-factors [:=> [:cat [:sequential Arm]] [:set :keyword]])
(m/=> armo [:=> [:cat Domain :any] Goal])
(m/=> alternatives [:=> [:cat Domain [:maybe Arm] :keyword] [:vector :any]])
(m/=> editso [:=> [:cat Domain [:maybe Arm] :any] Goal])
(m/=> valid-armo [:=> [:cat [:sequential :map] :any] Goal])
(m/=> within-budgeto [:=> [:cat Arm :any [:maybe [:int {:min 0}]]] Goal])
(m/=> not-refutedo [:=> [:cat [:maybe [:or [:set Arm] [:sequential Arm]]] :any] Goal])
(m/=> unexplored-factoro [:=> [:cat Domain [:sequential Arm] :any] Goal])
(m/=> overlayo [:=> [:cat [:maybe Arm] :any :any] Goal])
(m/=> candidateo [:=> [:cat :map :any] Goal])
