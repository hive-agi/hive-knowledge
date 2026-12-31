(ns hive-knowledge.vector.embed-gate-test
  "P3.3: embedder batch entry points go through weave/submit. A broker forced
   into :critical rejects fast with :broker/heap-critical and the embedder is
   never invoked. Real hive-weave brokers, no with-redefs: the sentinel is
   started in the wanted state with a sample interval long enough that no tick
   moves it during the test."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-knowledge.vector.embed-gate :as gate]
            [hive-knowledge.vector.index :as vindex]
            [hive-knowledge.vector.proximum-store :as pstore]
            [hive-weave.broker :as weave]
            [hive-schemas.test :as hst]
            [hive-test.mutation :as mut]))

;; The cost model as schema-driven facets. estimate-bytes is exact arithmetic,
;; so the relation restates it; bytes->cost is a ceiling into MiB, never 0.
(hst/deftrifecta-from-schema estimate-bytes-law
  hive-knowledge.vector.embed-gate/estimate-bytes
  {:in        [:cat [:vector [:string {:max 40}]] [:int {:min 1 :max 1024}]]
   :out       nat-int?
   :rel       (fn [[texts dim] out]
                (= out (+ (* (count texts) dim 4)
                          (reduce + 0 (map #(+ gate/per-string-overhead-bytes (* 2 (count %))) texts)))))
   :num-tests 100})

(hst/deftrifecta-from-schema bytes->cost-law
  hive-knowledge.vector.embed-gate/bytes->cost
  {:in        [:cat [:int {:min 0 :max 100000000}]]
   :out       pos-int?
   :rel       (fn [[n] out]
                (and (>= out 1)
                     (>= (* out 1048576) n)
                     (or (= out 1) (< (* (dec out) 1048576) n))))
   :num-tests 200})

(mut/deftest-mutations cost-mutants-are-caught
  hive-knowledge.vector.embed-gate/bytes->cost
  [["floor instead of ceiling" (fn [n] (max 1 (quot n 1048576)))]
   ["zero for an empty batch" (fn [n] (long (Math/ceil (/ (double n) 1048576))))]]
  (fn []
    (is (= 1 (gate/bytes->cost 0)))
    (is (= 2 (gate/bytes->cost 1048577)))))

(defn- broker-in [state]
  (weave/start-broker! {:gate-opts     {:capacity 64 :unit :mib :name "test-gate"}
                        :sentinel-opts {:name "test-heap" :start-state state
                                        :interval-ms 3600000}}))

(defn- with-broker [state f]
  (let [b (broker-in state)]
    (try (f b) (finally (weave/stop-broker! b)))))

(defn- counting-embedder []
  (let [calls (atom 0)]
    [calls (fn [_text] (swap! calls inc) (float-array 4))]))

(deftest cost-model
  (is (= (+ (* 2 384 4) 56 2 56 6) (gate/estimate-bytes ["a" "abc"] 384)))
  (is (= 1 (gate/bytes->cost 0)))
  (is (= 1 (gate/bytes->cost 1048576)))
  (is (= 2 (gate/bytes->cost 1048577))))

(deftest critical-broker-rejects-without-invoking-embedder
  (with-broker :critical (fn [b]
    (let [[calls embed-fn] (counting-embedder)]
      (testing "embed-batch"
        (let [res (gate/embed-batch ["x" "y" "z"] embed-fn {:broker b})]
          (is (r/err? res))
          (is (= :broker/heap-critical (:error res)))
          (is (= 0 @calls))))
      (testing "vector.index/reindex-all! surfaces the Result, indexes nothing"
        (let [res (vindex/reindex-all! nil {:broker b :embed-fn embed-fn
                                            :query-fn (fn [& _] [{:id "e1" :content "hello"}])})]
          (is (= :broker/heap-critical (:error res)))
          (is (= 0 (:reindexed res)))
          (is (= 0 @calls))))
      (testing "proximum-store/reindex-from-datahike! surfaces the Result"
        (let [res (pstore/reindex-from-datahike! nil {:broker b :embed-fn embed-fn
                                                      :query-fn (fn [_] [{:done-task/id "t1"
                                                                          :done-task/title "t"}])})]
          (is (= :broker/heap-critical (:error res)))
          (is (= 0 @calls))))))))

(deftest normal-broker-admits-and-embeds
  (with-broker :normal (fn [b]
    (let [[calls embed-fn] (counting-embedder)
          res (gate/embed-batch ["x" "y"] embed-fn {:broker b})]
      (is (r/ok? res))
      (is (= 2 (count (:ok res)) @calls))
      (testing "chunked indexing counts every chunk"
        (let [indexed (atom [])
              res (gate/index-chunked! (range 5)
                                       {:broker b :chunk-size 2 :->text str
                                        :embed-fn embed-fn
                                        :index! (fn [item _] (swap! indexed conj item))})]
          (is (= {:ok {:indexed 5}} res))
          (is (= [0 1 2 3 4] @indexed))))))))

(deftest budget-timeout-is-returned-not-retried
  (let [submits (atom 0)
        b (reify weave/IResourceBroker
            (submit [_ _] (swap! submits inc) (r/err :budget/timeout {:requested 1}))
            (broker-stats [_] {}))
        [calls embed-fn] (counting-embedder)
        res (gate/index-chunked! (range 10) {:broker b :chunk-size 2 :->text str
                                             :embed-fn embed-fn :index! (constantly true)})]
    (is (= :budget/timeout (:error res)))
    (is (= 0 (:indexed res)))
    (is (= 1 @submits) "first rejection stops the batch; no internal retry")
    (is (= 0 @calls))))
