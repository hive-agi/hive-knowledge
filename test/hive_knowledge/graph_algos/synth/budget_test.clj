(ns hive-knowledge.graph-algos.synth.budget-test
  "The measured budget table over its `m/=>` contracts: a loop is schedulable
   exactly when it has a measured entry, and the total is their sum."
  (:require [clojure.test :refer [deftest is]]
            [hive-knowledge.graph-algos.synth.budget :as budget]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(hst/deftrifecta-from-schema entry-law
  hive-knowledge.graph-algos.synth.budget/entry
  {:in        [:cat [:enum :hits :kcore :triangle :communities :betweenness :gaps :conductance :nope]]
   :out       [:or [:map [:ok budget/BudgetEntry]] [:map [:error [:= :budget/unmeasured]]]]
   ;; ok exactly for the measured loops, and the ok value is the table row
   :rel       (fn [[k] out]
                (if (budget/schedulable? k)
                  (= (get budget/measured k) (:ok out))
                  (= :budget/unmeasured (:error out))))
   :num-tests 100})

(deftest-golden schedulable-golden
  "test/golden/graph_algos/synth/budget-schedulable.edn"
  (into (sorted-map) (map (juxt identity budget/schedulable?))
        [:hits :kcore :triangle :communities :betweenness :gaps :conductance :contradictions :nope]))

(deftest every-budget-exceeds-its-measured-cost
  (is (every? (fn [{:keys [cost-ms budget-ms]}] (< cost-ms budget-ms)) (vals budget/measured)))
  (is (= (reduce + (map :budget-ms (vals budget/measured))) (budget/total-cost-ms)))
  (is (not-any? budget/schedulable? budget/unmeasured)))
