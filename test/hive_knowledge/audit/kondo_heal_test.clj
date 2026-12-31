(ns hive-knowledge.audit.kondo-heal-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.audit.kondo-heal :as kh]))

(def findings
  [{:type :unresolved-symbol :message "Unresolved symbol: T"           :filename "a.clj" :row 10 :col 5 :level :error}
   {:type :unresolved-symbol :message "Unresolved symbol: cache-entry" :filename "b.clj" :row 20 :col 5 :level :error}
   {:type :unresolved-symbol :message "Unresolved symbol: zzz"         :filename "c.clj" :row 30 :col 5 :level :error}
   {:type :invalid-arity     :message "called with 3 args"             :filename "d.clj" :row 40 :col 5 :level :error}
   {:type :namespace-name-mismatch :message "ns mismatch"              :filename "e.clj" :row 1  :col 5 :level :error}])

;; port 1: finding -> enclosing top-level macro-call head qn
(def enclosing
  {"a.clj" "uncomplicate.commons.core/with-release"
   "b.clj" "hive-dsl.adt/defadt"
   "c.clj" "some.ns/mystery"})
(defn resolve-enclosing [f] (get enclosing (:filename f)))

;; port 2: head qn -> MacroKind ADT
(defn macro-oracle [head]
  (case head
    "uncomplicate.commons.core/with-release" (kh/macro-kind :macro-kind/binding {:target-qn "clojure.core/let"})
    "hive-dsl.adt/defadt"                    (kh/macro-kind :macro-kind/generative {})
    (kh/macro-kind :macro-kind/unknown {})))

(defn chain []
  (kh/default-classifiers {:resolve-enclosing resolve-enclosing :macro-oracle macro-oracle}))

(deftest plan-partitions
  (let [p (kh/plan (chain) findings)]
    (testing "binding/def macro -> :lint-as"
      (is (= {"uncomplicate.commons.core/with-release" "clojure.core/let"} (:lint-as p))))
    (testing "var-generating macro -> :needs-hook"
      (is (= #{"hive-dsl.adt/defadt"} (:needs-hook p))))
    (testing "invalid-arity + namespace-name-mismatch stay :genuine, never suppressed"
      (is (= #{:invalid-arity :namespace-name-mismatch} (set (map :type (:genuine p))))))
    (testing "unknown enclosing macro is surfaced, not touched"
      (is (= [:unresolved-macro] (map :reason (:unclassified p)))))))

(deftest emits-symbol-config
  (let [cfg (kh/->lint-as-config (kh/plan (chain) findings))]
    (is (= '{:lint-as {uncomplicate.commons.core/with-release clojure.core/let}} cfg))))
