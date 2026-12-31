;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.synth.loop-gaps-test
  (:require [clojure.test :refer [deftest testing is]]
            [hive-knowledge.graph-algos.synth.loop-gaps :as gaps]
            [hive-knowledge.graph-algos.synth.loop-communities :as comm]
            [hive-knowledge.graph-algos.protocols :as p]
            [hive-test.golden :refer [deftest-golden]]))

(defrecord StubReader [edges nodes-by-tag]
  p/IKgReader
  (-nodes [_ _] [])
  (-edges [_ _] edges)
  (-node-ids-by-tag [_ _ tag] (get nodes-by-tag tag []))
  (-neighbors [_ _ _ _] []))

(deftest no-communities-error
  (testing "Without prior community detection, gaps loop errors clearly"
    (reset! comm/community-store {})
    (let [shouted (atom [])
          loop    (->> (gaps/->GapsLoop (->StubReader [] {})
                                        (fn [f] (swap! shouted conj f))))
          result  (p/-run loop ::snapshot {})]
      (is (= :no-communities-detected (:error result))))))

(deftest gap-detected-when-no-pointer
  (testing "Community of size ≥5 with no pointer tag emits a gap"
    (reset! comm/community-store {"a" "C1" "b" "C1" "c" "C1"
                                  "d" "C1" "e" "C1"
                                  "x" "C2"})
    (let [edges  [{:from "a" :to "b" :confidence 1.0}
                  {:from "b" :to "c" :confidence 1.0}
                  {:from "c" :to "d" :confidence 1.0}
                  {:from "d" :to "e" :confidence 1.0}
                  {:from "a" :to "c" :confidence 1.0}]
          shouted (atom [])
          loop    (gaps/->GapsLoop (->StubReader edges {}) ; no pointer tags
                                   (fn [f] (swap! shouted conj f)))
          {:keys [ok]} (p/-run loop ::snapshot {})]
      (is (= 1 (:gaps-count ok)))
      (is (= 1 (count @shouted)))
      (is (= :pointer-gap-detected (-> @shouted first :event)))
      (let [gap (first (:gaps ok))]
        (is (= "C1" (:community gap)))
        (is (= 5 (:size gap)))
        (is (some #{(:anchor gap)} ["a" "b" "c" "d" "e"]))))))

(deftest no-gap-when-pointer-present
  (testing "Pointer-tagged member suppresses gap finding"
    (reset! comm/community-store {"a" "C1" "b" "C1" "c" "C1"
                                  "d" "C1" "e" "C1"})
    (let [edges  [{:from "a" :to "b" :confidence 1.0}]
          shouted (atom [])
          loop    (gaps/->GapsLoop
                   (->StubReader edges {"library-pointer" ["a"]})
                   (fn [f] (swap! shouted conj f)))
          {:keys [ok]} (p/-run loop ::snapshot {})]
      (is (zero? (:gaps-count ok)))
      (is (zero? (count @shouted))))))

(deftest small-community-skipped
  (testing "Community below min-size is ignored even without pointer"
    (reset! comm/community-store {"a" "C1" "b" "C1"})
    (let [shouted (atom [])
          loop    (gaps/->GapsLoop (->StubReader [] {})
                                   (fn [f] (swap! shouted conj f)))
          {:keys [ok]} (p/-run loop ::snapshot {:min-size 5})]
      (is (zero? (:gaps-count ok))))))

(deftest-golden gaps-loop-golden
  "test/golden/graph_algos/synth/loop-gaps.edn"
  (let [saved @comm/community-store]
    (try
      (reset! comm/community-store {"a" "C1" "b" "C1" "c" "C1" "x" "C2" "y" "C2"})
      (let [edges [{:from "a" :to "b" :confidence 2.0} {:from "b" :to "c" :confidence 1.0}
                   {:from "x" :to "y" :confidence 1.0}]
            loop  (gaps/->GapsLoop (->StubReader edges {"topic-pointer" ["y"]}) nil)
            res   (p/-run loop ::snapshot {:min-size 2})]
        {:result  res
         :current (gaps/current-gaps)
         :name    (p/-loop-name (gaps/make-loop))})
      (finally (reset! comm/community-store saved)))))
