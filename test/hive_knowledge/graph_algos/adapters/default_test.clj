(ns hive-knowledge.graph-algos.adapters.default-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-knowledge.graph-algos.protocols :as p]))

(deftest edge-read-honors-scope-and-propagates-failures
  (let [calls (atom [])
        edge {:kg-edge/from "a" :kg-edge/to "b"
              :kg-edge/relation :relates :kg-edge/confidence 0.7}
        reader (adapters/->DatahikeKgReader
                (fn [] (swap! calls conj :all)
                  [{:from "x" :to "y" :relation :relates}])
                (fn [scope] (swap! calls conj scope) [edge])
                true)]
    (testing "a scoped snapshot reads only scoped edges"
      (is (= [{:from "a" :to "b" :relation :relates :confidence 0.7}]
             (p/-edges reader {:scope "project-a"})))
      (is (= ["project-a"] @calls)))
    (testing "an unscoped snapshot uses the arc reader"
      (is (= "x" (:from (first (p/-edges reader nil)))))
      (is (= ["project-a" :all] @calls)))
    (let [boom   (fn [& _] (throw (ex-info "offline" {:kind :io})))
          strict (adapters/->DatahikeKgReader boom boom true)
          lenient (adapters/->DatahikeKgReader boom boom false)]
      (testing "a strict reader never mistakes a failing read for an empty graph"
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"offline"
                              (p/-edges strict nil)))
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"offline"
                              (p/-edges strict {:scope "project-a"}))))
      (testing "the default lenient reader keeps answering [] for its other callers"
        (is (= [] (p/-edges lenient nil)))
        (is (= [] (p/-edges lenient {:scope "project-a"})))))))
