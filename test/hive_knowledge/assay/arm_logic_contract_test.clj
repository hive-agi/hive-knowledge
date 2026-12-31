(ns hive-knowledge.assay.arm-logic-contract-test
  "Schema-driven facets for the pure predicates of `assay.arm-logic`, and a
   golden over its relations run through core.logic."
  (:require [clojure.core.logic :as l]
            [hive-knowledge.assay.arm-logic :as al]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(def ^:private SmallArm
  [:map-of [:enum :schema :carto :desc] [:enum :a :b]])

(hst/deftrifecta-from-schema matches-law
  hive-knowledge.assay.arm-logic/matches?
  {:in          [:cat SmallArm SmallArm]
   :out         :boolean
   :rel         (fn [[arm part] out] (= out (every? (fn [[f v]] (= v (get arm f))) part)))
   :golden-path "test/golden/assay/arm-logic-matches.edn"
   :num-tests   200})

(hst/deftrifecta-from-schema distance-law
  hive-knowledge.assay.arm-logic/distance
  {:in          [:cat SmallArm SmallArm]
   :out         [:int {:min 0}]
   ;; a metric: symmetric, zero on itself, bounded by the key union
   :rel         (fn [[a b] out]
                  (and (= out (al/distance b a))
                       (zero? (al/distance a a))
                       (<= out (count (distinct (concat (keys a) (keys b)))))))
   :golden-path "test/golden/assay/arm-logic-distance.edn"
   :num-tests   200})

(hst/deftrifecta-from-schema varied-factors-law
  hive-knowledge.assay.arm-logic/varied-factors
  {:in          [:vector {:gen/max 4} SmallArm]
   :out         [:set :keyword]
   :rel         (fn [arms out]
                  (= out (set (filter #(< 1 (count (distinct (map (fn [a] (get a %)) arms))))
                                      (distinct (mapcat keys arms))))))
   :golden-path "test/golden/assay/arm-logic-varied-factors.edn"
   :num-tests   200})

(def ^:private ConstraintIn
  [:or
   [:map [:constraint/forbid SmallArm]]
   [:map [:constraint/when SmallArm] [:constraint/then SmallArm]]
   [:map [:other [:enum 1]]]])

(hst/deftrifecta-from-schema satisfies-constraint-law
  hive-knowledge.assay.arm-logic/satisfies-constraint?
  {:in          [:cat SmallArm ConstraintIn]
   :out         :boolean
   :rel         (fn [[arm c] out]
                  (= out (cond (:constraint/forbid c) (not (al/matches? arm (:constraint/forbid c)))
                               (:constraint/when c) (or (not (al/matches? arm (:constraint/when c)))
                                                        (al/matches? arm (:constraint/then c)))
                               :else true)))
   :golden-path "test/golden/assay/arm-logic-satisfies.edn"
   :num-tests   200})

(def ^:private dom {:schema [:full :compact] :carto [:off :on]})
(def ^:private inc0 {:schema :full :carto :off})

(deftest-golden arm-relations-golden
  "test/golden/assay/arm-logic-relations.edn"
  {:armo       (count (l/run* [a] (al/armo dom a)))
   :valid      (vec (sort-by pr-str (l/run* [a] (al/armo dom a)
                                      (al/valid-armo [{:constraint/forbid {:carto :on}}] a))))
   :budget-0   (count (l/run* [a] (al/armo dom a) (al/within-budgeto inc0 a 0)))
   :budget-nil (count (l/run* [a] (al/armo dom a) (al/within-budgeto inc0 a nil)))
   :not-refuted (count (l/run* [a] (al/armo dom a) (al/not-refutedo #{inc0} a)))
   :unexplored (vec (sort (l/run* [f] (al/unexplored-factoro dom [inc0 {:schema :compact :carto :off}] f))))
   :overlay    (l/run* [a] (al/overlayo {:x 1 :schema :full} {:schema :compact} a))
   :candidates (count (l/run* [a] (al/candidateo {:domain dom :incumbent inc0 :budget 1
                                                   :refutations #{} :history [] :constraints []}
                                                  a)))})
