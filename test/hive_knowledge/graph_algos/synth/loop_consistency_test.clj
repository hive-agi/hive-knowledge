;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.synth.loop-consistency-test
  (:require [clojure.test :refer [deftest testing is]]
            [hive-knowledge.graph-algos.synth.loop-consistency :as cons]
            [hive-knowledge.graph-algos.protocols :as p]
            [hive-test.golden :refer [deftest-golden]]))

(defrecord StubReader [edges]
  p/IKgReader
  (-nodes [_ _] [])
  (-edges [_ _] edges)
  (-node-ids-by-tag [_ _ _] [])
  (-neighbors [_ _ _ _] []))

(deftest no-cycle-no-finding
  (testing "Acyclic graph yields zero findings"
    (let [edges  [{:from "A" :to "B" :relation :supersedes}
                  {:from "B" :to "C" :relation :supersedes}]
          shouted (atom [])
          loop    (cons/->ConsistencyLoop (->StubReader edges)
                                          (fn [f] (swap! shouted conj f)))
          {:keys [ok]} (p/-run loop ::snapshot {})]
      (is (zero? (:findings-count ok)))
      (is (zero? (count @shouted))))))

(deftest supersedes-cycle-detected
  (testing "Cycle A-supersedes->B->A emits finding"
    (let [edges  [{:from "A" :to "B" :relation :supersedes}
                  {:from "B" :to "A" :relation :supersedes}]
          shouted (atom [])
          loop    (cons/->ConsistencyLoop (->StubReader edges)
                                          (fn [f] (swap! shouted conj f)))
          {:keys [ok]} (p/-run loop ::snapshot {})]
      (is (= 1 (:findings-count ok)))
      (is (= 1 (count @shouted)))
      (is (= :high (-> @shouted first :priority)))
      (is (= :supersedes (-> @shouted first :relation))))))

(deftest only-watched-relations-checked
  (testing "Cycles in :refines (non-watched) are ignored"
    (let [edges  [{:from "A" :to "B" :relation :refines}
                  {:from "B" :to "A" :relation :refines}]
          shouted (atom [])
          loop    (cons/->ConsistencyLoop (->StubReader edges)
                                          (fn [f] (swap! shouted conj f)))
          {:keys [ok]} (p/-run loop ::snapshot {})]
      (is (zero? (:findings-count ok))))))

(deftest contradicts-cycle-detected
  (testing "Cycle in :contradicts also emits finding"
    (let [edges  [{:from "X" :to "Y" :relation :contradicts}
                  {:from "Y" :to "X" :relation :contradicts}]
          shouted (atom [])
          loop    (cons/->ConsistencyLoop (->StubReader edges)
                                          (fn [f] (swap! shouted conj f)))
          {:keys [ok]} (p/-run loop ::snapshot {})]
      (is (= 1 (:findings-count ok)))
      (is (= :contradicts (-> @shouted first :relation))))))

(deftest-golden consistency-loop-golden
  "test/golden/graph_algos/synth/loop-consistency.edn"
  (let [edges [{:from "A" :to "B" :relation :supersedes} {:from "B" :to "A" :relation "supersedes"}
               {:from "X" :to "Y" :relation :contradicts} {:from "Y" :to "Z" :relation :contradicts}
               {:from "Z" :to "X" :relation :contradicts} {:from "P" :to "Q" :relation :refines}
               {:from "Q" :to "P" :relation :refines}]
        res   (p/-run (cons/->ConsistencyLoop (->StubReader edges) nil) ::snapshot {})]
    {:count    (get-in res [:ok :findings-count])
     :findings (vec (sort-by (juxt :relation :size) (cons/current-findings)))
     :name     (p/-loop-name (cons/make-loop))}))
