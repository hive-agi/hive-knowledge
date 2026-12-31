;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.reseat-test
  "A guard built before `hive-knowledge.guard.engine` was reloaded is an
   instance of the old `DefaultGuard` class. These tests reload the engine
   namespace for real and check that the live guard is moved onto the new
   class, keeping its sources and its rules atom."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.protocol :as proto]
            [hive-knowledge.guard.addon :as ga]
            [hive-guard.core.engine :as engine]
            [hive-guard.core.source :as source]
            [hive-spi.guard.ports :as gp]
            [hive-knowledge.guard.isolated-ledger :as il]))

(use-fixtures :each il/isolated-ledger)

(def ^:private rules
  [{:rule/id :t/deny-sed
    :rule/phases #{:pre-tool}
    :rule/match {:match/tool ["Bash"] :match/input-pattern "sed"}
    :rule/verdict :deny
    :rule/reason "structural edits go through carto"}])

(defn- current-class
  "The DefaultGuard class the engine namespace defines NOW."
  []
  (class (engine/->DefaultGuard [] (atom []))))

(defn- reload-engine!
  "Reload the engine namespace, so every DefaultGuard built before is stale."
  []
  (require 'hive-guard.core.engine :reload))

(deftest reseat-leaves-anything-but-a-stale-guard-unchanged
  (let [g    (engine/->DefaultGuard [] (atom []))
        stub (reify gp/IGuard
               (evaluate [_ _] nil)
               (rules [_] [])
               (refresh! [_] nil))]
    (is (identical? g (engine/reseat g)) "a current instance is kept")
    (is (identical? stub (engine/reseat stub)) "a non-DefaultGuard guard is kept")
    (is (nil? (engine/reseat nil)))))

(deftest reseat-moves-a-stale-guard-onto-the-reloaded-class
  (let [src   (source/make-inline-source :source/test rules)
        stale (engine/make-guard [src])]
    (reload-engine!)
    (let [g' (engine/reseat stale)]
      (testing "the old instance really is stale after the reload"
        (is (not= (current-class) (class stale))))
      (is (= (current-class) (class g')))
      (is (identical? (:rules-atom stale) (:rules-atom g')) "same rules atom")
      (is (= (:sources stale) (:sources g')) "same sources")
      (is (= [:t/deny-sed] (mapv :rule/id (gp/rules g')))))))

(deftest the-live-guard-is-reseated-after-an-engine-reload
  (let [a (ga/make-addon)]
    (try
      (proto/initialize! a {:sources [(source/make-inline-source :source/test rules)]
                            :mode :enforce :ledger-path false})
      (let [before (ga/guard)]
        (reload-engine!)
        (is (not= (current-class) (class (ga/guard))) "stale until the next use")
        (is (map? (ga/refresh!)))
        (let [after (ga/guard)]
          (is (= (current-class) (class after)) "refresh! re-seats the live guard")
          (is (identical? (:rules-atom before) (:rules-atom after)))
          (is (= 1 (ga/rule-count)))))
      (finally (proto/shutdown! a)))))
