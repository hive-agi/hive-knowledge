;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.audit.malli-instrument-test
  "CARTO-VERIFY Rung 2 contract: an instrumented m/=> fn throws on a wrong-type
   call and passes a well-typed one; unstrument restores the raw var.

   Hermetic — instruments only a fixture var defined here; the global malli
   function-schema registry is snapshot-and-restored per test, so nothing leaks
   into the shared JVM."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [malli.core :as m]
            [hive-knowledge.audit.malli-instrument :as mi-audit]))

(def ^:private reg-atom @#'m/-function-schemas*)

(defn- with-registry-snapshot [f]
  (let [snap @reg-atom] (try (f) (finally (reset! reg-atom snap)))))

(use-fixtures :each with-registry-snapshot)

(defn labelize
  "Hermetic fixture fn — schema'd string->string; never a production var."
  [s]
  (str "L:" s))

(deftest instrument-enforces-contract-then-reversible
  ;; this-ns derived from the var's own metadata — NOT (ns-name *ns*), which at
  ;; run time is the caller's ns (e.g. user), so labelize would register/resolve
  ;; under the wrong ns and nothing would instrument.
  (let [this-ns (ns-name (:ns (meta #'labelize)))]
    (m/-register-function-schema! this-ns 'labelize [:=> [:cat :string] :string] nil)
    (let [r (mi-audit/instrument-nses! [this-ns])]
      (testing "reports the scoped instrumentation"
        (is (= :instrumented (:status r)))
        (is (contains? (set (:nses r)) this-ns))
        (is (= 1 (:fn-count r))))
      (testing "wrong-type arg THROWS at runtime (the contract fires)"
        (is (thrown? clojure.lang.ExceptionInfo (labelize 42))))
      (testing "well-typed call PASSES through"
        (is (= "L:hi" (labelize "hi")))))
    (testing "unstrument restores the raw var (reversible in the shared JVM)"
      (mi-audit/unstrument-nses! [this-ns])
      (is (= "L:hi" (labelize "hi")) "valid call still works")
      (is (= "L:42" (labelize 42)) "wrong-type no longer throws — raw fn runs"))))
