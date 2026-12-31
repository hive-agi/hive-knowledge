;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.artifacts.memory-types-test
  "The artifact-lane memory types: the data value matches the shape the host
   registry expects, and registration goes through a port, never the host's
   persisting registry. The real host is exercised in
   `memory-types-host-test`."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.artifacts.memory-types :as mt]
            [hive-knowledge.host.memory-types :as host-types]
            [malli.core :as m]))

(deftest the-definitions-are-the-four-types-in-the-registry-shape
  ;; `definitions` returns the constant, so this test is where a malformed
  ;; edit to `type-defs` fails.
  (is (= #{:evidence :sighting :fixture-record :artifact}
         (set (keys (mt/definitions)))))
  (is (m/validate mt/TypeDefs (mt/definitions))
      (pr-str (m/explain mt/TypeDefs (mt/definitions))))
  (testing "the shape rejects what the host would mis-handle"
    (is (not (m/validate mt/TypeDef {:description "" :abstraction 2 :duration :medium
                                     :mcp? true :catchup nil})))
    (is (not (m/validate mt/TypeDef {:description "x" :abstraction 2 :duration :forever
                                     :mcp? true :catchup nil})))))

(deftest the-descriptions-do-not-promise-an-applied-duration
  (testing "the host ignores a non-permanent registry default, so no description may say it is applied"
    (doseq [t [:artifact :fixture-record]
            :let [d (get-in (mt/definitions) [t :description])]]
      (is (re-find #"(?i)explicitly" d) (name t)))))

(deftest install-records-four-calls-through-the-port
  (let [calls (atom [])
        r     (mt/install! (fn [k v] (swap! calls conj [k v]) k))]
    (is (= 4 (count @calls)))
    (is (= (mt/definitions) (into {} @calls)))
    (is (= (set (keys (mt/definitions))) (set (:types r))))))

(deftest install-defaults-to-the-host-seam-writer
  (let [calls (atom [])]
    (binding [host-types/*writer* (fn [k v] (swap! calls conj [k v]) k)]
      (is (= 4 (count (:types (mt/install!))))))
    (is (= (mt/definitions) (into {} @calls)))))

(deftest install-refuses-invalid-definitions-as-a-result-error
  (let [calls (atom [])
        bad   (assoc-in (mt/definitions) [:artifact :duration] :forever)
        r     (mt/install! (fn [k v] (swap! calls conj [k v]) k) bad)]
    (is (= :artifacts/invalid-type-defs (:error r)))
    (is (some? (:explain r)) "says what did not match")
    (is (empty? @calls) "nothing reaches the host")
    (is (not (contains? r :types)))))
