(ns hive-knowledge.graph.similarity-incremental-test
  "Incremental refresh of the global signature index: on a token mismatch
   only the nodes touched by observed edge writes are re-signed; a full
   rebuild happens on :force?, on a cold cache, when the dirty set exceeds
   the threshold, or when the token moved by more than the observed writes.

   `build` is a recording stub; no KG, no edge store."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.graph.similarity :as sim]))

(defn- sig [degree] {:degree degree :outgoing-types {} :incoming-types {}
                     :outgoing-neighbors #{} :incoming-neighbors #{}})

(defn- recording-build [calls result]
  (fn [opts] (swap! calls conj opts) result))

(def ^:private cached {:token 10 :index {"a" (sig 1) "b" (sig 2) "c" (sig 3)}})

(deftest token-match-is-a-hit-test
  (let [calls (atom [])
        out (sim/refresh-signature-index
             {:cached cached :dirty {:nodes #{} :net 0} :token 10
              :build (recording-build calls {})})]
    (is (= :hit (:mode out)))
    (is (= (:index cached) (:index out)))
    (is (empty? @calls))))

(deftest dirty-nodes-only-are-resigned-test
  (let [calls (atom [])
        out (sim/refresh-signature-index
             {:cached cached :dirty {:nodes #{"a" "d"} :net 1} :token 11
              :build (recording-build calls {"a" (sig 5) "d" (sig 1)})})]
    (is (= :incremental (:mode out)))
    (is (= [{:node-ids #{"a" "d"}}] @calls) "only the dirty ids are fetched")
    (is (= {"a" (sig 5) "b" (sig 2) "c" (sig 3) "d" (sig 1)} (:index out)))))

(deftest node-left-without-edges-is-dropped-test
  (let [out (sim/refresh-signature-index
             {:cached cached :dirty {:nodes #{"c"} :net -1} :token 9
              :build (constantly {"c" (sig 0)})})]
    (is (= :incremental (:mode out)))
    (is (not (contains? (:index out) "c")))))

(deftest full-rebuild-cases-test
  (testing ":force?"
    (is (= :full (:mode (sim/refresh-signature-index
                         {:cached cached :dirty {:nodes #{"a"} :net 1} :token 11
                          :force? true :build (constantly {})})))))
  (testing "cold cache"
    (is (= :full (:mode (sim/refresh-signature-index
                         {:cached nil :dirty {:nodes #{"a"} :net 1} :token 11
                          :build (constantly {})})))))
  (testing "dirty set above the threshold"
    (let [many (set (map str (range (inc sim/dirty-rebuild-threshold))))]
      (is (= :full (:mode (sim/refresh-signature-index
                           {:cached cached :dirty {:nodes many :net 1} :token 11
                            :build (constantly {})}))))))
  (testing "token moved by more than the observed writes"
    (is (= :full (:mode (sim/refresh-signature-index
                         {:cached cached :dirty {:nodes #{"a"} :net 1} :token 15
                          :build (constantly {})})))))
  (testing "token moved with nothing observed"
    (is (= :full (:mode (sim/refresh-signature-index
                         {:cached cached :dirty {:nodes #{} :net 0} :token 11
                          :build (constantly {})}))))))

(deftest record-edge-write-test
  (let [s0 {:nodes #{} :net 0}]
    (is (= {:nodes #{"x" "y"} :net 1}
           (sim/record-edge-write s0 :kg/edge-added {:from "x" :to "y"})))
    (is (= {:nodes #{"x" "y"} :net -1}
           (sim/record-edge-write s0 :kg/edge-removed {:from "x" :to "y"})))
    (is (= s0 (sim/record-edge-write s0 :kg/edge-updated {:from "x" :to "y"}))
        "a confidence update does not change a signature")))
