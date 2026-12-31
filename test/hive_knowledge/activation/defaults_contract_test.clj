(ns hive-knowledge.activation.defaults-contract-test
  "Golden over the starter rule set as installed: count, ids, cooldowns and
   goal tags, so a change to the data is a reviewed diff."
  (:require [clojure.test :refer [use-fixtures]]
            [hive-knowledge.activation.defaults :as defaults]
            [hive-knowledge.activation.registry :as reg]
            [hive-knowledge.activation.rule :as rule]
            [hive-test.golden :refer [deftest-golden]]))

(use-fixtures :each (fn [t] (reg/clear!) (t) (reg/clear!)))

(deftest-golden default-rules-golden
  "test/golden/activation/default-rules.edn"
  (let [n (defaults/install!)]
    {:installed n
     :rules     (mapv (fn [r] [(:id r) (rule/cooldown r) (rule/cap r) (rule/lane r)
                               (get-in r [:then :goal :tags])])
                      (reg/rules))}))
