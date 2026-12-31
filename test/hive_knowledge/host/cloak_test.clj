(ns hive-knowledge.host.cloak-test
  "The hive.cloak seam as hive-knowledge sees it. On this classpath cloak is
   absent, so every assertion here is the absent behaviour: a write that asks
   to be sealed is refused, any other write passes; the LLM gate opens;
   consent refuses. The open gate and local askers behave the same either way."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-knowledge.host.cloak :as cloak]))

(deftest this-classpath-has-no-cloak
  (is (false? (cloak/available?))))

(deftest a-sealing-write-is-refused-never-written-plain
  (doseq [params [{:content "x" :sealed true}
                  {:content "x" :sealed "true"}
                  {:content "x" :hint "h"}
                  {:content_file "/tmp/f"}]]
    (testing (pr-str params)
      (is (= :seal/cloak-absent (:error (cloak/prepare-add {} params))))
      (is (= :seal/cloak-absent (:error (cloak/prepare-edit {} (assoc params :id "e"))))))))

(deftest a-plain-write-passes-unchanged
  (doseq [params [{:content "x"} {:content "x" :sealed false} {:content "x" :sealed "false"} {:content "x" :hint ""}]]
    (is (= (r/ok params) (cloak/prepare-add {} params)) (pr-str params))))

(deftest a-batch-fails-on-its-first-sealing-operation
  (let [res (cloak/prepare-batch {} cloak/prepare-add {:operations [{:content "a"} {:content "b" :sealed true}]})]
    (is (= :seal/cloak-absent (:error res)))
    (is (= 1 (:index res))))
  (is (= (r/ok {:operations [{:content "a"} {:content "b"}]})
         (cloak/prepare-batch {} cloak/prepare-add {:operations [{:content "a"} {:content "b"}]}))))

(deftest seal-deps-resolve-without-cloak
  (is (r/ok? (cloak/seal-deps))))

(deftest the-llm-gate-opens
  (is (nil? (cloak/current-gate)))
  (is (= :allow (:decision (cloak/permit (cloak/current-gate) [{:content "x"}] nil))))
  (is (true? (cloak/allowed? nil [] nil)))
  (is (= cloak/open-permit (cloak/permit cloak/open-gate [] nil)) "the open gate needs no cloak")
  (is (true? (cloak/allowed? cloak/open-gate [] nil))))

(deftest consent-refuses-and-local-askers-answer
  (is (= :seal/denied (:error (cloak/ask! (cloak/consent-for "notify") {:kind :guard-ask}))))
  (is (= :deny (cloak/channel (cloak/deny-consent))))
  (let [asker (cloak/local-asker :stub (fn [_] (r/ok :granted)))]
    (is (= :stub (cloak/channel asker)))
    (is (= (r/ok :granted) (cloak/ask! asker {:kind :guard-ask})))))
