;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.audit.malli-kondo-types-test
  "emit-types! turns registered malli m/=> schemas into a clj-kondo
   :type-mismatch imports config, idempotently, scoped to a project.

   Isolated — writes only to ephemeral tmp dirs; the global malli
   function-schema registry is snapshot-and-restored per test."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [malli.core :as m]
            [hive-knowledge.audit.malli-kondo-types :as mkt]))

(def ^:private reg-atom @#'m/-function-schemas*)

(defn- with-registry-snapshot [f]
  (let [snap @reg-atom]
    (try (f) (finally (reset! reg-atom snap)))))

(use-fixtures :each with-registry-snapshot)

(def ^:private fixture-ns 'hive-knowledge.audit.malli-kondo-types-test.fixture)

(defn- register-fixture-schemas! []
  (m/-register-function-schema! fixture-ns 'add   [:=> [:cat :int :int] :int] nil)
  (m/-register-function-schema! fixture-ns 'label [:=> [:cat :string] :keyword] nil))

(defn- tmp-root []
  (str (.getAbsolutePath (io/file (System/getProperty "java.io.tmpdir")))
       "/mkt-test-" (System/nanoTime) "-" (rand-int 1000000)))

(deftest imports-path-is-project-scoped-artifact
  (is (= "/proj/.clj-kondo/imports/metosin/malli-types-clj/config.edn"
         (mkt/imports-config-path "/proj"))))

(deftest emit-writes-type-mismatch-then-idempotent
  (register-fixture-schemas!)
  (let [root (tmp-root)
        r1   (mkt/emit-types! root :nses [fixture-ns])
        cfg  (edn/read-string (slurp (mkt/imports-config-path root)))
        r2   (mkt/emit-types! root :nses [fixture-ns])]
    (testing "first emit writes the config"
      (is (= :written (:status r1)))
      (is (= 1 (:ns-count r1)))
      (is (= 2 (:fn-count r1))))
    (testing "config carries the fixture ns's fn type-schemas"
      (is (= #{'add 'label}
             (set (keys (get-in cfg [:linters :type-mismatch :namespaces fixture-ns]))))))
    (testing "re-emit of identical schemas is an unchanged no-op"
      (is (= :unchanged (:status r2))))))

(deftest emit-noops-without-schemas
  (let [root (tmp-root)
        r    (mkt/emit-types! root :nses ['mkt.test.absent-ns])]
    (is (= :noop (:status r)))
    (is (not (.exists (io/file (mkt/imports-config-path root)))))))
