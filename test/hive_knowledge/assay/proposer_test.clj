;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.assay.proposer-test
  "Arm-space relations and the logic proposer.

   Soundness property over generated ProposalContexts: every proposed arm is
   the incumbent overlaid with a factor-space point, valid, within budget, not
   refuted, not already measured, and the ranking puts every
   unexplored-touching arm before the rest."
  (:require [clojure.core.logic :as l]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-knowledge.assay.arm-logic :as al]
            [hive-knowledge.assay.proposer :as p]))

(def dom {:schema  [:full :compact]
          :carto   [:off :on]
          :lessons [:none :some]
          :desc    [:a :b]})

(def inc0 {:schema :full :carto :off :lessons :none :desc :a})

(def compact-needs-carto
  {:constraint/when {:schema :compact} :constraint/then {:carto :on}})

;; =============================================================================
;; Relations
;; =============================================================================

(deftest armo-enumerates-the-cartesian-product
  (is (= 16 (count (distinct (l/run* [a] (al/armo dom a))))))
  (is (every? #(= (set (keys dom)) (set (keys %)))
              (l/run* [a] (al/armo dom a)))))

(deftest valid-armo-applies-constraints-as-data
  (let [arms (l/run* [a] (al/armo dom a) (al/valid-armo [compact-needs-carto] a))]
    (is (= 12 (count arms)))
    (is (not-any? #(= [:compact :off] [(:schema %) (:carto %)]) arms)))
  (let [arms (l/run* [a] (al/armo dom a)
                     (al/valid-armo [{:constraint/forbid {:lessons :some :desc :b}}] a))]
    (is (= 12 (count arms)))))

(deftest within-budgeto-bounds-edit-distance
  (is (= 5 (count (l/run* [a] (al/armo dom a) (al/within-budgeto inc0 a 1)))))
  (is (= 1 (count (l/run* [a] (al/armo dom a) (al/within-budgeto inc0 a 0)))))
  (is (= 16 (count (l/run* [a] (al/armo dom a) (al/within-budgeto inc0 a nil))))))

(deftest not-refutedo-is-exact-match-only
  (let [refuted #{(assoc inc0 :carto :on) {:carto :on}}
        arms    (set (l/run* [a] (al/armo dom a) (al/not-refutedo refuted a)))]
    (is (= 15 (count arms)))
    (is (not (contains? arms (assoc inc0 :carto :on))))
    (testing "an arm containing a refuted partial map is NOT excluded"
      (is (contains? arms (assoc inc0 :carto :on :desc :b))))))

(deftest unexplored-factoro-finds-never-varied-factors
  (is (= #{:schema :carto :lessons :desc}
         (set (l/run* [f] (al/unexplored-factoro dom [] f)))))
  (is (= #{:lessons :desc}
         (set (l/run* [f] (al/unexplored-factoro
                           dom [inc0 (assoc inc0 :schema :compact :carto :on)] f))))))

(deftest overlayo-keeps-factors-outside-the-space
  (is (= [{:x 1 :carto :on}]
         (l/run* [a] (al/overlayo {:x 1 :carto :off} {:carto :on} a)))))

;; =============================================================================
;; Proposer (ProposalContext -> Result<[Levels]>)
;; =============================================================================

(defn- ctx [& {:as m}]
  (merge {:proposal/incumbent inc0 :proposal/factors dom :proposal/refuted #{}}
         m))

(deftest propose-orders-unexplored-first
  (let [{:keys [ok]} (p/propose
                      (ctx :proposal/budget 1
                           :proposal/history [inc0 (assoc inc0 :schema :compact :carto :on)]
                           :proposal/constraints [compact-needs-carto]))]
    (is (= 3 (count ok)))
    (is (= #{(assoc inc0 :lessons :some) (assoc inc0 :desc :b)}
           (set (take 2 ok))))
    (testing "arms touching only explored factors come last"
      (is (= (assoc inc0 :carto :on) (last ok))))))

(deftest propose-excludes-incumbent-and-refutations
  (let [{:keys [ok]} (p/propose (ctx :proposal/budget 1
                                     :proposal/refuted #{(assoc inc0 :desc :b)}))]
    (is (= 3 (count ok)))
    (is (not-any? #{inc0 (assoc inc0 :desc :b)} ok))))

(deftest propose-preserves-incumbent-keys-outside-the-space
  (let [{:keys [ok]} (p/propose (ctx :proposal/incumbent (assoc inc0 :model :haiku)
                                     :proposal/budget 1))]
    (is (= 4 (count ok)))
    (is (every? #(= :haiku (:model %)) ok))))

(deftest propose-respects-limit
  (is (= 2 (count (:ok (p/propose (ctx :proposal/limit 2)))))))

(deftest propose-rejects-bad-context
  (is (= :proposer/invalid-context (:error (p/propose nil))))
  (is (= :proposer/invalid-context (:error (p/propose (ctx :proposal/factors :bad)))))
  (is (= :proposer/invalid-context (:error (p/propose (ctx :proposal/incumbent nil)))))
  (is (= :proposer/invalid-context (:error (p/propose (ctx :proposal/budget -1)))))
  (is (= :proposer/invalid-context (:error (p/propose (ctx :proposal/limit 0))))))

(deftest propose-answers-empty-for-an-empty-factor-space
  (testing "the ProposalContext schema admits {} factors; enumerate answers []"
    (is (= {:ok []} (p/propose (ctx :proposal/factors {}))))))

(deftest propose-measures-a-partial-incumbent-by-moved-factors
  (testing "factors the incumbent lacks are not edits until a candidate sets them"
    (let [{:keys [ok]} (p/propose {:proposal/incumbent {}
                                   :proposal/factors {:h [1 2 3] :x [1 2 3] :W [1 2]}
                                   :proposal/refuted #{}
                                   :proposal/budget 2})]
      (is (= 29 (count ok)))
      (is (every? #(<= 1 (count %) 2) ok)))))

(deftest proposer-descriptor-names-a-resolvable-fn
  (is (= #'p/propose (resolve (:proposer/propose p/proposer)))))

;; =============================================================================
;; Trifecta: soundness over generated contexts
;; =============================================================================

(def ^:private gen-arm
  (apply gen/hash-map (mapcat (fn [[f ls]] [f (gen/elements ls)]) dom)))

(def ^:private gen-ctx
  (gen/let [incumbent   gen-arm
            history     (gen/vector gen-arm 0 4)
            refuted     (gen/set gen-arm {:max-elements 4})
            budget      (gen/elements [nil 0 1 2 3])
            constrain?  gen/boolean]
    (cond-> {:proposal/factors     dom
             :proposal/incumbent   incumbent
             :proposal/history     history
             :proposal/refuted     refuted
             :proposal/constraints (if constrain? [compact-needs-carto] [])}
      budget (assoc :proposal/budget budget))))

(defn run-propose
  "Contract view of propose: the context it saw and what it returned."
  [c]
  {:ctx c :result (p/propose c)})

(defn- sound?
  [{:keys [ctx result]}]
  (let [{:proposal/keys [incumbent history refuted budget constraints]} ctx
        arms       (:ok result)
        unexplored (p/unexplored-factors {:domain dom :history history})
        touches?   (fn [a] (boolean (some #(not= (get a %) (get incumbent %)) unexplored)))
        in-space?  (fn [a] (every? (fn [[f ls]] (some #{(get a f)} ls)) dom))]
    (and (vector? arms)
         (every? in-space? arms)
         (every? (fn [a] (every? #(al/satisfies-constraint? a %) constraints)) arms)
         (every? #(or (nil? budget) (<= (al/distance incumbent %) budget)) arms)
         (not-any? (set refuted) arms)
         (not-any? (conj (set history) incumbent) arms)
         (= arms (vec (concat (filter touches? arms) (remove touches? arms)))))))

(def ^:private cases
  {:unbounded (ctx)
   :budget-1  (ctx :proposal/budget 1
                   :proposal/history [inc0 (assoc inc0 :schema :compact :carto :on)]
                   :proposal/constraints [compact-needs-carto])
   :refuted   (ctx :proposal/budget 1
                   :proposal/refuted #{(assoc inc0 :desc :b)})})

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta propose-soundness
  hive-knowledge.assay.proposer-test/run-propose
  {:golden-path   "test/golden/assay/propose-soundness.edn"
   :cases         cases
   :gen           gen-ctx
   :pred          sound?
   :property-type :pred
   :num-tests     100
   :mutations
   [["ignore-refutations" (fn [c] (run-propose (dissoc c :proposal/refuted)))]
    ["ignore-budget"      (fn [c] (run-propose (dissoc c :proposal/budget)))]
    ["ignore-constraints" (fn [c] (run-propose (dissoc c :proposal/constraints)))]
    ["reverse-order"      (fn [c] (update-in (run-propose c) [:result :ok]
                                             (comp vec reverse)))]]
   :assert (fn [] (is (sound? (run-propose (:budget-1 cases)))))})
