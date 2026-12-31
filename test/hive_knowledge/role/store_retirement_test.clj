(ns hive-knowledge.role.store-retirement-test
  (:require [cheshire.core :as json]
            [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-contracts.role.ports :as rp]
            [hive-knowledge.role.store :as store]
            [hive-test.trifecta :refer [deftrifecta]]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn- stub-store [entries]
  (let [writes (atom [])
        query (fn [{:keys [tags]}]
                {:text (json/generate-string
                        (filter (fn [entry]
                                  (every? (set (:tags entry)) tags))
                                @entries))})
        add (fn [args]
              (swap! writes conj args)
              (swap! entries conj (assoc args :created (str (+ 10 (count @entries)))
                                              :id (str (count @entries))))
              {:text "ok"})]
    {:store (store/make-memory-role-store {:query query :add add})
     :writes writes}))

(defn- retire [s id] (store/retire-role! s id))

(deftrifecta retirement-law
  hive-knowledge.role.store-retirement-test/retire
  {:apply? true
   :cases {:one [(-> (stub-store (atom [])) :store) :role/reviewer]}
   :golden-path "test/golden/role/retirement.edn"
   :xf #(select-keys % [:removed? :role/id])
   :gen (gen/tuple (gen/return (-> (stub-store (atom [])) :store))
                   (gen/elements [:role/a :role/b]))
   :pred #(and (:removed? %) (keyword? (:role/id %)))
   :num-tests 20
   :mutations [["no-retirement" (fn [_ _] {:removed? false})]]})

(deftest tombstone-hides-older-revisions-and-recreation-restores-role
  (let [entries (atom [])
        {:keys [store writes]} (stub-store entries)
        original {:role/id :role/a :role/name "Original" :role/tags ["old"]}]
    (rp/put-role! store original)
    (is (= original (select-keys (rp/get-role store :role/a) (keys original))))
    (is (= 1 (count (rp/list-roles store {:tags ["old"]}))))
    (store/retire-role! store :role/a)
    (is (nil? (rp/get-role store :role/a)))
    (is (= [] (rp/list-roles store {})))
    (is (= [] (rp/list-roles store {:tags ["old"]})))
    (is (= {:role/id :role/a :role/deleted? true}
           (clojure.edn/read-string (:content (last @writes)))))
    (rp/put-role! store {:role/id :role/a :role/name "Recreated"})
    (is (= "Recreated" (:role/name (rp/get-role store :role/a))))
    (is (= 1 (count (rp/list-roles store {}))))))
