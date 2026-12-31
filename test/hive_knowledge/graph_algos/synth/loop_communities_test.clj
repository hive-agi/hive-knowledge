(ns hive-knowledge.graph-algos.synth.loop-communities-test
  "CommunitiesLoop over a stub reader and a recording writer, then its
   readers. The store is restored after each test."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.synth.loop-communities :as comm]
            [hive-knowledge.graph-algos.synth.test-support :as ts]
            [hive-test.golden :refer [deftest-golden]]))

(use-fixtures :each ts/restore-stores)

(def ^:private two-cliques
  "Two triangles joined by one edge: Louvain splits them."
  (into ts/kite [{:from "e" :to "f" :relation :relates :confidence 1.0}
                 {:from "d" :to "f" :relation :relates :confidence 1.0}]))

(deftest-golden communities-loop-golden
  "test/golden/graph_algos/synth/loop-communities.edn"
  (let [writes (atom [])
        res    (p/-run (comm/->CommunitiesLoop (ts/reader two-cliques {}) (ts/->UniformWeights)
                                               (ts/->RecordingWriter writes))
                       ::snap {})
        cs     (comm/list-communities)]
    {:status      (if (:ok res) :ok (:error res))
     :node-count  (get-in res [:ok :node-count])
     :writes      (count @writes)
     :sizes       (mapv :size cs)
     :partition   (vec (sort (map (fn [{:keys [community]}] (vec (sort (comm/members community)))) cs)))
     :same-a-b    (= (comm/lookup "a") (comm/lookup "b"))
     :unseen      (comm/members ::none)}))

(deftest make-loop-wires-the-default-adapters
  (is (= :communities (p/-loop-name (comm/make-loop))))
  (is (satisfies? p/ISynthLoop (comm/make-loop nil))))
