(ns hive-knowledge.role.ref-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-contracts.role.ports :as rp]
            [hive-knowledge.role.composer :as composer]))

(deftrifecta normalize-role-ref-law
  hive-knowledge.role.composer/normalize-role-ref
  {:golden-path "test/golden/role/normalize-ref.edn"
   :cases {:bare "reviewer"
           :qualified "role/reviewer"
           :keyword :role/reviewer
           :inline {:role/id :role/reviewer :role/name "Reviewer"}
           :empty ""
           :foreign "other/reviewer"}
   :gen (gen/elements ["reviewer" "role/reviewer" :role/reviewer "" "other/reviewer"])
   :pred (fn [out] (or (nil? out) (keyword? out) (map? out)))
   :mutations [["never-coerce" identity]
               ["wrong-namespace" (fn [_] :other/reviewer)]]})

(deftest string-role-ref-reaches-store-as-keyword
  (let [seen (atom [])
        store (reify rp/IRoleStore
                (get-role [_ ref]
                  (swap! seen conj ref)
                  (when (= ref :role/reviewer)
                    {:role/id :role/reviewer :role/name "Reviewer"
                     :role/system-prompt "Review carefully"}))
                (list-roles [_ _] [])
                (put-role! [_ _] nil))
        router (reify rp/IModelRouter
                 (resolve-model [_ _] nil)
                 (model-tier [_ _] nil)
                 (known-aliases [_] #{}))
        role-composer (composer/default-role-composer {:store store :router router})]
    (is (= "Review carefully"
           (:system-prompt (rp/compose role-composer "reviewer" {} {}))))
    (is (= "Review carefully"
           (:system-prompt (rp/compose role-composer :role/ignored
                                       {:role "role/reviewer"} {}))))
    (is (= [:role/reviewer :role/reviewer] @seen))))
