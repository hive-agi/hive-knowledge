(ns hive-knowledge.crystal.catchup-prompt-deferred-test
  "An empty catchup input reads as not loaded, never as an empty knowledge base."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.crystal.synthesis :as synth]))

(def ^:private prompt #'synth/build-catchup-prompt)

(deftest empty-inputs-are-not-an-empty-knowledge-base
  (let [p (prompt {})]
    (testing "an empty section says its input was not loaded"
      (is (re-find #"NOT evidence that the project has none" p))
      (is (not (re-find #"\n\(none\)\n" p))))
    (testing "all-empty inputs forbid an empty-knowledge-base claim"
      (is (re-find #"Do NOT describe the knowledge base as empty" p)))))

(deftest loaded-inputs-carry-no-empty-inputs-rule
  (let [p (prompt {:axioms [{:id "ax-1" :content "an axiom"}]})]
    (is (re-find #"\[ax-1\] an axiom" p))
    (is (not (re-find #"Do NOT describe the knowledge base as empty" p)))))
