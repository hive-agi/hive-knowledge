(ns hive-knowledge.graph-algos.synth.loop-betweenness-test
  "BetweennessLoop over a stub reader and a recording writer (ports, no
   redefinition), then its readers. The store is restored after each test."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.synth.loop-betweenness :as bc]
            [hive-knowledge.graph-algos.synth.test-support :as ts]
            [hive-test.golden :refer [deftest-golden]]))

(use-fixtures :each ts/restore-stores)

(defn- run []
  (let [writes (atom [])
        res    (p/-run (bc/->BetweennessLoop (ts/reader) (ts/->UniformWeights) (ts/->RecordingWriter writes))
                       ::snap {})]
    {:result (update res :ok dissoc :max)
     :writes (count @writes)
     :top    (mapv first (bc/top-n 2))
     :c>e    (> (bc/lookup "c") (bc/lookup "e"))
     :unseen (bc/lookup "zz")}))

(deftest-golden betweenness-loop-golden
  "test/golden/graph_algos/synth/loop-betweenness.edn"
  (run))

(deftest make-loop-wires-the-default-adapters
  (is (satisfies? p/ISynthLoop (bc/make-loop)))
  (is (= :betweenness (p/-loop-name (bc/make-loop nil)))))
