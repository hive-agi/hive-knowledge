;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.artifacts.memory-types-host-test
  "`install!` against the REAL hive-mcp memory type registry (hive-mcp is on
   the :test classpath).

   The host persists every registered type into the user's config.edn through
   `hive-mcp.config.core/set-config-value!`. Every test here runs with
   `hive-mcp.config.core/*config-source*` bound to an in-memory atom source,
   under which that write stays in the atom, so nothing touches ~/.config."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [hive-knowledge.artifacts.memory-types :as mt]
            [hive-mcp.config.core :as config]
            [hive-mcp.config.source :as config-source]
            [hive-mcp.memory.type-registry :as type-registry]))

(def ^:dynamic *persisted*
  "The in-memory atom standing in for the user's config during a test."
  nil)

(defn- isolate-config [f]
  (let [cfg (atom {})]
    (binding [config/*config-source* (config-source/atom-source cfg {})
              *persisted*            cfg]
      (f))))

(use-fixtures :each isolate-config)

(deftest install-registers-the-four-definitions-in-the-real-host
  (let [before (type-registry/catchup-categories)
        result (mt/install!)]
    (is (= (set (keys (mt/definitions))) (set (:types result))))
    (doseq [[k d] (mt/definitions)]
      (is (= d (type-registry/type-def k)) (name k)))
    (is (= before (type-registry/catchup-categories))
        "none of the four is a catchup lane")
    (is (every? (set (type-registry/mcp-types))
                ["evidence" "sighting" "fixture-record" "artifact"]))
    (is (= (mt/definitions)
           (select-keys (get-in @*persisted* [:memory :type-registry :extensions])
                        (keys (mt/definitions))))
        "the persist went to the bound source, not to the real config file")))

(deftest install-is-idempotent-in-the-real-host
  (mt/install!)
  (let [snap #(select-keys (type-registry/registry) (keys (mt/definitions)))
        once (snap)]
    (mt/install!)
    (is (= once (snap)))))

;; Pins TODAY's host behaviour, card [HIVE-ARTIFACTS-H1]: `effective-duration`
;; applies only a permanent registry default, so the :medium and :long
;; declared in the definitions do not reach an add. When H1 lands this test
;; fails on purpose: update it to the registered durations then.
(deftest the-host-ignores-the-declared-default-duration-today
  (mt/install!)
  (let [effective-duration (requiring-resolve 'hive-mcp.tools.memory.crud.write/effective-duration)]
    (is (= "long" (effective-duration "artifact" nil))
        "artifact declares :medium, an add without duration lands long")
    (is (= "long" (effective-duration "fixture-record" nil)))
    (is (= "medium" (effective-duration "artifact" :medium))
        "an explicit duration is honoured: writers must pass it")))
