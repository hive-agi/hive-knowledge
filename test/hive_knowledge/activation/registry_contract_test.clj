(ns hive-knowledge.activation.registry-contract-test
  "Golden over the registry lifecycle: register, order, deregister, and the
   two refusals (no :id, unknown condition key)."
  (:require [clojure.test :refer [use-fixtures]]
            [hive-knowledge.activation.registry :as reg]
            [hive-test.golden :refer [deftest-golden]]))

(use-fixtures :each (fn [t] (reg/clear!) (t) (reg/clear!)))

(defn- refused? [thunk]
  (try (thunk) :accepted (catch Exception _ :refused)))

(deftest-golden registry-lifecycle-golden
  "test/golden/activation/registry-lifecycle.edn"
  (let [n     (reg/register-many! [{:id :b :when {:tool #{"code"}}} {:id :a :cooldown 5}])
        ids   (mapv :id (reg/rules))
        cools (mapv :cooldown (reg/rules))
        _     (reg/deregister! :a)
        after (mapv :id (reg/rules))]
    {:count            n
     :ordered-ids      ids
     :cooldowns        cools
     :after-deregister after
     :no-id            (refused? #(reg/register! {:when {}}))
     :unknown-key      (refused? #(reg/register! {:id :c :when {:bogus 1}}))
     :replaced         (do (reg/register! {:id :b :cooldown 7})
                           (mapv (juxt :id :cooldown) (reg/rules)))}))
