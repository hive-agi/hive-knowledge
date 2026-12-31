;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.activation.condition-test
  "Conditions as an open set, compiled once.

   Two groups carry the weight. The REFUSAL group, because an ignored
   condition would make a rule fire more widely than written, which is the
   worst failure available here. And the DIFFERENTIAL group, because the
   compiled path replaced a hand-rolled conjunction and the only honest way to
   claim the semantics survived is to run both over many contexts."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.activation.condition :as cond]
            [hive-knowledge.activation.registry :as reg]
            [hive-knowledge.activation.rule :as rule]))

(def ctx {:tool-name "code" :cues #{"carto" "write-form"} :caller-id "c1"})

(defn holds? [when-map c] ((cond/compile-when when-map) c))

;; =============================================================================
;; The semantics that existed before, unchanged
;; =============================================================================

(deftest tool-and-cues-and-cues-all-read-as-they-always-did
  (is (holds? {:tool #{"code"}} ctx))
  (is (not (holds? {:tool #{"fs"}} ctx)))
  (is (holds? {:cues #{"carto" "absent"}} ctx) ":cues is ANY")
  (is (not (holds? {:cues #{"absent"}} ctx)))
  (is (holds? {:cues-all #{"carto" "write-form"}} ctx) ":cues-all is ALL")
  (is (not (holds? {:cues-all #{"carto" "absent"}} ctx))))

(deftest entries-are-anded
  (is (holds? {:tool #{"code"} :cues #{"carto"}} ctx))
  (is (not (holds? {:tool #{"fs"} :cues #{"carto"}} ctx))))

(deftest a-nil-value-constrains-nothing
  (testing "the old readings said nil :tool matches every tool"
    (is (holds? {:tool nil :cues #{"carto"}} ctx))
    (is (holds? {:cues nil} ctx))))

(deftest an-empty-condition-matches-everything
  (testing "deliberate: an always-eligible rule needs no special casing"
    (is (holds? {} ctx))
    (is (holds? nil ctx))
    (is (= cond/always (cond/compile-when {})))))

;; =============================================================================
;; What was impossible before
;; =============================================================================

(deftest negation
  (is (holds? {:not-cues #{"deploy"}} ctx))
  (is (not (holds? {:not-cues #{"carto"}} ctx))))

(deftest caller-scoping
  (is (holds? {:caller #{"c1"}} ctx))
  (is (not (holds? {:caller #{"other"}} ctx))))

(deftest disjunction-of-compound-conditions
  (testing "the flat map is a conjunction and cannot say (A and B) OR (C and D)"
    (let [c {:any-of [{:tool #{"fs"} :cues #{"path"}}
                      {:tool #{"code"} :cues #{"write-form"}}]}]
      (is (holds? c ctx))
      (is (not (holds? c (assoc ctx :tool-name "git")))))))

(deftest all-of-and-none-of
  (is (holds? {:all-of [{:tool #{"code"}} {:cues #{"carto"}}]} ctx))
  (is (not (holds? {:all-of [{:tool #{"code"}} {:cues #{"absent"}}]} ctx)))
  (is (holds? {:none-of [{:cues #{"deploy"}}]} ctx))
  (is (not (holds? {:none-of [{:cues #{"carto"}}]} ctx))))

(deftest the-algebra-nests
  (is (holds? {:all-of [{:any-of [{:cues #{"absent"}} {:cues #{"carto"}}]}
                        {:none-of [{:tool #{"fs"}}]}]}
              ctx)))

;; =============================================================================
;; Refusal — the load-bearing group
;; =============================================================================

(deftest an-unknown-condition-key-throws-rather-than-matching-everything
  (testing "silently ignoring it would widen the rule to every context"
    (is (thrown? clojure.lang.ExceptionInfo
                 (cond/compile-when {:no-such-condition #{"x"}})))))

(deftest the-refusal-names-the-key-and-what-is-known
  (let [d (try (cond/compile-when {:typo #{"x"}})
               (catch clojure.lang.ExceptionInfo e (ex-data e)))]
    (is (= :typo (:condition/key d)))
    (is (contains? (set (:condition/known d)) :cues)
        "the message tells the author what was available")))

(deftest a-nested-unknown-key-also-refuses
  (is (thrown? clojure.lang.ExceptionInfo
               (cond/compile-when {:any-of [{:cues #{"a"}} {:bogus #{"b"}}]}))))

(deftest valid?-answers-without-throwing
  (is (true? (cond/valid? {:cues #{"a"}})))
  (is (false? (cond/valid? {:bogus #{"a"}}))))

(deftest the-registry-refuses-a-bad-condition-at-REGISTER-time
  (testing "the author sees it where it was typed, not on some later tool call"
    (reg/clear!)
    (is (thrown? clojure.lang.ExceptionInfo
                 (reg/register! {:id :bad :when {:bogus #{"x"}} :then {}})))
    (is (empty? (reg/rules)) "and nothing was installed")))

;; =============================================================================
;; Compilation is an optimisation, not a behaviour change
;; =============================================================================

(deftest a-registered-rule-carries-its-compiled-predicate
  (reg/clear!)
  (let [r (reg/register! {:id :r :when {:cues #{"carto"}} :then {}})]
    (is (some? (rule/compiled-pred r)))
    (is (rule/matches? r ctx))))

(deftest a-rule-built-outside-the-registry-still-matches
  (testing "compiled-pred falls back to compiling now, so a hand-built rule in
            a test needs no registration"
    (let [r (rule/rule {:id :hand :when {:cues #{"carto"}} :then {}})]
      (is (rule/matches? r ctx)))))

(deftest compiling-does-not-change-rule-equality
  (testing "the predicate rides in metadata, so a compiled rule still equals an
            identical uncompiled one"
    (let [r (rule/rule {:id :r :when {:cues #{"carto"}} :then {}})]
      (is (= r (rule/with-pred r))))))

;; =============================================================================
;; Differential: compiled agrees with the hand-rolled conjunction it replaced
;; =============================================================================

(defn- interpreted
  "The pre-compilation implementation, kept here as the oracle."
  [r {:keys [tool-name cues]}]
  (let [{:keys [tool] :as cm} (get r :when {})]
    (boolean (and (or (nil? tool) (contains? (set tool) tool-name))
                  (or (nil? (:cues cm)) (seq (set/intersection (set (:cues cm)) (set cues))))
                  (or (nil? (:cues-all cm)) (set/subset? (set (:cues-all cm)) (set cues)))))))

(deftest compiled-agrees-with-the-implementation-it-replaced
  (testing "over many contexts, because one context is a weak witness"
    (let [pool ["carto" "write-form" "test" "deploy" "malli" "deps" "edn" "addon"]
          rules (for [tool [nil #{"code"} #{"fs" "code"}]
                      cues [nil #{"carto"} #{"carto" "deploy"}]
                      all [nil #{"carto"} #{"carto" "write-form"}]]
                  (rule/rule {:id :x
                              :when (cond-> {}
                                      tool (assoc :tool tool)
                                      cues (assoc :cues cues)
                                      all (assoc :cues-all all))
                              :then {}}))
          contexts (for [_ (range 150)]
                     {:tool-name (rand-nth ["code" "fs" "git" nil])
                      :cues (set (repeatedly (inc (rand-int 4)) #(rand-nth pool)))
                      :caller-id "c"})
          disagreements (for [r rules c contexts
                              :when (not= (interpreted r c) (rule/matches? r c))]
                          [(:when r) c])]
      (is (empty? disagreements)
          (str "compiled and interpreted disagreed on " (count disagreements) " pairs")))))
