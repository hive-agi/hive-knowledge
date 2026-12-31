(ns hive-knowledge.agent.multi-batch-bindings-test
  "The parallel wave boundary must convey bindings without help from its caller."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.agent.multi-batch :as mb]))

(def ^:dynamic *caller* nil)

(deftest parallel-wave-conveys-caller-bindings
  (testing "every op in a multi-op (parallel) wave sees the caller, on a worker thread"
    (let [caller-thread (Thread/currentThread)
          ops [{:id "a"} {:id "b"} {:id "c"}]
          ;; Deliberately not a bound-fn: execute-wave owns binding conveyance.
          execute-op (fn [op]
                       {:id (:id op)
                        :caller *caller*
                        :worker? (not (identical? caller-thread (Thread/currentThread)))})]
      (doseq [caller ["enclave:first" "enclave:second" nil]]
        (let [results (binding [*caller* caller]
                        (mb/execute-wave ops execute-op))]
          (is (= (mapv :id ops) (mapv :id results)))
          (is (= (repeat 3 caller) (map :caller results)))
          (is (every? :worker? results)))))))

(deftest sequential-wave-retains-caller-bindings
  (binding [*caller* "enclave:single"]
    (is (= [] (mb/execute-wave [] (fn [_] *caller*))))
    (is (= ["enclave:single"] (mb/execute-wave [{:id "a"}] (fn [_] *caller*))))))
