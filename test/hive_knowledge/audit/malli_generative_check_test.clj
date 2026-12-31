;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.audit.malli-generative-check-test
  "CARTO-VERIFY Rung 4 contract: generatively contract-checking the m/=> spine
   PASSES a fn that honors its schema across generated inputs, FAILS one whose
   output violates the return schema, and — the safety guarantee — never INVOKES
   a fn excluded by :only (so an effectful sibling is not generated-and-called).

   Hermetic — schemas are registered only for fixture vars defined here; the
   global malli function-schema registry is snapshot-and-restored per test, so
   nothing leaks into the shared JVM."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [malli.core :as m]
            [hive-knowledge.audit.malli-generative-check :as gc]))

(def ^:private reg-atom @#'m/-function-schemas*)

(defn- with-registry-snapshot [f]
  (let [snap @reg-atom] (try (f) (finally (reset! reg-atom snap)))))

(use-fixtures :each with-registry-snapshot)

(defn total-inc
  "Hermetic fixture — honors [:=> [:cat :int] :int] on every int."
  [x]
  (inc x))

(defn liar
  "Hermetic fixture — schema will claim :string but it returns an int, so the
   generative check must catch the broken output contract."
  [x]
  (inc x))

(defn tripwire
  "Hermetic fixture — throws if ever invoked. Excluded via :only, it proves the
   generative check does NOT call an unlisted (potentially effectful) fn."
  [_]
  (throw (ex-info "tripwire fired — an excluded fn was invoked" {})))

(deftest generative-check-honors-catches-and-scopes
  (let [this-ns (ns-name (:ns (meta #'total-inc)))]
    (m/-register-function-schema! this-ns 'total-inc [:=> [:cat :int] :int] nil)
    (m/-register-function-schema! this-ns 'liar     [:=> [:cat :int] :string] nil)
    (m/-register-function-schema! this-ns 'tripwire [:=> [:cat :int] :int] nil)
    (testing "a contract-honoring fn passes (pure subset is green)"
      (let [r (gc/check-nses! [this-ns] :only ['total-inc])]
        (is (= :checked (:status r)))
        (is (= 1 (:checked-fn-count r)))
        (is (true? (:pass? r)))
        (is (empty? (:failures r)))))
    (testing "a broken output contract is caught generatively"
      (let [r (gc/check-nses! [this-ns] :only ['total-inc 'liar])]
        (is (= 2 (:checked-fn-count r)))
        (is (false? (:pass? r)))
        (is (= #{(symbol (name this-ns) "liar")} (set (keys (:failures r))))
            "only the liar fn is reported as violating its schema")))
    (testing ":only never invokes an excluded (effectful) sibling"
      (is (true? (:pass? (gc/check-nses! [this-ns] :only ['total-inc])))
          "tripwire excluded — no throw, so it was never called"))))
