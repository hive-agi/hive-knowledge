(ns hive-knowledge.graph-algos.synth.loop-kcore-test
  "KcoreLoop over a stub reader and a recording writer, then its readers. The
   store is restored after each test."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.synth.loop-kcore :as kcore]
            [hive-knowledge.graph-algos.synth.test-support :as ts]
            [hive-test.golden :refer [deftest-golden]]))

(use-fixtures :each ts/restore-stores)

(deftest-golden kcore-loop-golden
  "test/golden/graph_algos/synth/loop-kcore.edn"
  (let [writes (atom [])
        res    (p/-run (kcore/->KcoreLoop (ts/reader) (ts/->UniformWeights) (ts/->RecordingWriter writes))
                       ::snap {})]
    {:result   res
     :writes   (sort-by :id @writes)
     :coreness (mapv kcore/lookup ["a" "c" "e" "zz"])
     :2-core   (vec (sort (kcore/at-least 2)))
     :1-core   (count (kcore/at-least 1))}))

(deftest make-loop-wires-the-default-adapters
  (is (= :kcore (p/-loop-name (kcore/make-loop))))
  (is (satisfies? p/ISynthLoop (kcore/make-loop nil))))
