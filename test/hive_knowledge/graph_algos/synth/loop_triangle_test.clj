(ns hive-knowledge.graph-algos.synth.loop-triangle-test
  "TriangleLoop over a stub reader and a recording writer, then its readers.
   The store is restored after each test."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.synth.loop-triangle :as tri]
            [hive-knowledge.graph-algos.synth.test-support :as ts]
            [hive-test.golden :refer [deftest-golden]]))

(use-fixtures :each ts/restore-stores)

(deftest-golden triangle-loop-golden
  "test/golden/graph_algos/synth/loop-triangle.edn"
  (let [writes (atom [])
        res    (p/-run (tri/->TriangleLoop (ts/reader) (ts/->UniformWeights) (ts/->RecordingWriter writes))
                       ::snap {})]
    {:status    (if (:ok res) :ok (:error res))
     :global    (get-in res [:ok :global-triangles])
     :writes    (count @writes)
     :triangles (mapv tri/triangle-count ["a" "c" "e" "zz"])
     :coef      (mapv tri/coef ["a" "c" "e" "zz"])}))

(deftest make-loop-wires-the-default-adapters
  (is (= :triangle (p/-loop-name (tri/make-loop))))
  (is (satisfies? p/ISynthLoop (tri/make-loop nil))))
