(ns hive-knowledge.memory.read-answer-test
  "A store that answers a failed read (an error map) reads as no entries at
   every hive-knowledge caller that holds the port directly."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-knowledge.memory.read-answer :as ra]
            [hive-knowledge.activation.resolver :as resolver]
            [hive-knowledge.catchup.lens :as lens]
            [hive-knowledge.catchup.lens-addon :as lens-addon]
            [hive-spi.memory.ports :as ports]
            [hive-spi.memory.registry :as mp]))

(def ^:private err-answer
  {:error :milvus/read-incomplete :failed ["memory"] :partial [{:id "p"}]})

(deftest failed-read-classification
  (testing "entries and nil are not failures"
    (is (false? (ra/failed-read? [])))
    (is (false? (ra/failed-read? nil)))
    (is (false? (ra/failed-read? [{:id "a"}]))))
  (testing "an error map or a non-entry sequence is a failure"
    (is (true? (ra/failed-read? err-answer)))
    (is (true? (ra/failed-read? {:success? false})))
    (is (true? (ra/failed-read? [[:error :x]])))))

(deftest entries-degrades-failed-read
  (is (= [] (ra/entries :t err-answer)))
  (is (= [] (ra/entries :t nil)))
  (is (= [{:id "a"}] (ra/entries :t (list {:id "a"})))))

(def ^:private failing-store
  (reify ports/IMemoryStore
    (query-entries [_ _] err-answer)))

(defn- with-failing-store [f]
  (let [prior (when (mp/store-set?) (mp/get-store))]
    (mp/set-store! failing-store)
    (try (f)
         (finally (if prior (mp/set-store! prior) (mp/reset-registry!))))))

(use-fixtures :each with-failing-store)

(deftest callers-see-no-entries-on-failed-read
  (testing "activation seed-ids: no ids, not the map's keys"
    (is (= [] (resolver/seed-ids {:tags ["x"]}))))
  (testing "catchup lens: no atlas notes and no in-progress rows"
    (is (= [] (lens-addon/atlas-entries "hive" lens/identity-lens)))
    (is (= [] (lens-addon/inprogress-tags "hive")))))
