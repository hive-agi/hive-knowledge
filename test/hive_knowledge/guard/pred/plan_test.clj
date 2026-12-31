(ns hive-knowledge.guard.pred.plan-test
  "`:pred/plan-memory-not-edn` with the parser port bound to the textual
   fallback, so no host is needed."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-guard.core.match :as match]
            [hive-knowledge.guard.pred.plan :as plan]))

(def edn-plan
  "# P\n\n```edn\n{:id \"p\" :title \"P\" :steps [{:id \"step-1\" :title \"a\"}\n {:id \"step-2\" :title \"b\" :depends-on [\"step-1\"]}]}\n```\n")

(def markdown-plan
  "# P\n\n## step-1: a\nDepends on: none.\n\n## step-2: b\nDepends on: step-1.\n")

(defn- judge [input]
  (binding [plan/*edn-plan?* plan/textual-edn-plan?]
    (plan/pred-plan-memory-not-edn {:tool/input input} {})))

(deftest a-markdown-plan-is-refused
  (is (true? (judge {:command "add" :type "plan" :content markdown-plan}))))

(deftest an-edn-plan-passes
  (is (false? (judge {:command "add" :type "plan" :content edn-plan}))))

(deftest only-plan-typed-writes-are-judged
  (is (false? (judge {:command "add" :type "note" :content markdown-plan})))
  (is (false? (judge {:command "query" :type "plan"})))
  (is (false? (judge {:command "add" :content markdown-plan}))))

(deftest edits-and-batches-are-judged-too
  (is (true? (judge {:command "edit" :type "plan" :content markdown-plan})))
  (is (true? (judge {:command "batch-add"
                     :operations [{:type "note" :content "x"}
                                  {:type "plan" :content markdown-plan}]})))
  (is (false? (judge {:command "batch-add"
                      :operations [{:type "plan" :content edn-plan}]}))))

(deftest string-keys-and-keyword-types-are-read-alike
  (is (true? (judge {"command" "add" "type" "plan" "content" markdown-plan})))
  (is (true? (judge {:command "add" :type :plan :content markdown-plan}))))

(deftest the-host-parser-decides-when-present
  (testing "a parser that rejects wins over a textual pass"
    (is (false? (plan/host-edn-plan? (fn [_ _] {:success false}) edn-plan))))
  (testing "a throwing parser is a rejection, not a crash"
    (is (false? (plan/host-edn-plan? (fn [_ _] (throw (ex-info "boom" {}))) edn-plan))))
  (is (true? (plan/host-edn-plan? (fn [_ _] {:success true}) edn-plan))))

(deftest registering-is-a-registration-not-an-edit
  (plan/register-preds!)
  (is (contains? (match/registered-preds) :pred/plan-memory-not-edn)))
