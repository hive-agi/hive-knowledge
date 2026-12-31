(ns hive-knowledge.graph-algos.synth.loop-hits-test
  "HitsLoop over a stub reader and a recording writer, then its readers. The
   store is restored after each test."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.synth.loop-hits :as hits]
            [hive-knowledge.graph-algos.synth.test-support :as ts]
            [hive-test.golden :refer [deftest-golden]]))

(use-fixtures :each ts/restore-stores)

(deftest-golden hits-loop-golden
  "test/golden/graph_algos/synth/loop-hits.edn"
  (let [writes (atom [])
        res    (p/-run (hits/->HitsLoop (ts/reader) (ts/->UniformWeights) (ts/->RecordingWriter writes))
                       ::snap {})]
    {:status     (if (:ok res) :ok (:error res))
     :nodes      (get-in res [:ok :nodes])
     :writes     (count @writes)
     :hub-nodes  (count (hits/top-hubs 10))
     :auth-top2  (count (hits/top-authorities 2))
     :unseen     [(hits/lookup-hub "zz") (hits/lookup-auth "zz")]
     :scored?    (pos? (+ (hits/lookup-hub "a") (hits/lookup-auth "b")))}))

(deftest make-loop-wires-the-default-adapters
  (is (= :hits (p/-loop-name (hits/make-loop))))
  (is (satisfies? p/ISynthLoop (hits/make-loop nil))))
