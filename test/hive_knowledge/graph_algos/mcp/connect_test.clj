(ns hive-knowledge.graph-algos.mcp.connect-test
  (:require [clojure.test :refer [deftest is]]
            [hive-knowledge.graph-algos.mcp.connect :as connect]
            [hive-knowledge.graph-algos.protocols :as p]))

(deftest connect-reports-edge-read-count-and-failure
  (let [snapshots (atom [])
        reader (reify p/IKgReader
                 (-nodes [_ _] [])
                 (-edges [_ snapshot]
                   (swap! snapshots conj snapshot)
                   [{:from "a" :to "b" :relation :relates :confidence 1.0}])
                 (-node-ids-by-tag [_ _ _] [])
                 (-neighbors [_ _ _ _] []))
        result (connect/handle-connect {:seeds ["a" "b"] :scope "team" :reader reader})]
    (is (= [{:scope "team"}] @snapshots))
    (is (= 1 (get-in result [:ok :edges-read])))
    (is (= 1 (count (get-in result [:ok :paths])))))
  (let [reader (reify p/IKgReader
                 (-nodes [_ _] [])
                 (-edges [_ _] (throw (ex-info "read offline" {})))
                 (-node-ids-by-tag [_ _ _] [])
                 (-neighbors [_ _ _ _] []))
        result (connect/handle-connect {:seeds ["a" "b"] :reader reader})]
    (is (= :edges-read-failed (:error result)))
    (is (empty? (get-in result [:ok :unreachable])))))
