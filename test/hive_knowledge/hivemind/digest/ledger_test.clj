(ns hive-knowledge.hivemind.digest.ledger-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.hivemind.digest.ledger :as ledger]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- w [caller] (ledger/->Waiter caller "p1" 7))

(defn- admit* [l key waiter now]
  (ledger/admit l key waiter now))

(deftest a-new-key-is-admitted-and-a-repeat-joins-its-waiters
  (let [[l o1] (admit* (ledger/empty-ledger) :k (w "a") 0)
        [l o2] (admit* l :k (w "b") 0)
        [l o3] (admit* l :k (w "b") 0)]
    (is (= [:new :inflight :inflight] [o1 o2 o3]))
    (is (= [(w "a") (w "b")] (get-in l [:inflight :k])) "a waiter is recorded once")
    (is (= 1 (ledger/pending-count l)))))

(deftest settling-parks-once-per-distinct-caller-and-drops-the-key
  (let [[l] (admit* (ledger/empty-ledger) :k (w "a") 0)
        [l] (admit* l :k (w "b") 0)
        l (ledger/settle l :k "ling-1" "digest" 5)]
    (is (empty? (:inflight l)))
    (testing "both readers of the in-flight key receive the digest"
      (is (= [{:a "ling-1" :m "digest" :since 7 :project "p1"}]
             (second (ledger/take-for l "a" 4 10000 5))))
      (is (= [{:a "ling-1" :m "digest" :since 7 :project "p1"}]
             (second (ledger/take-for l "b" 4 10000 5)))))))

(deftest a-taken-digest-is-handed-out-once
  (let [[l] (admit* (ledger/empty-ledger) :k (w "a") 0)
        l (ledger/settle l :k "ling-1" "digest" 5)
        [l taken] (ledger/take-for l "a" 4 10000 5)
        [_ again] (ledger/take-for l "a" 4 10000 5)]
    (is (= 1 (count taken)))
    (is (nil? again))))

(deftest a-refused-admit-keeps-digests-other-callers-wait-for
  (let [limits {:max-pending 2}
        [l] (admit* (ledger/empty-ledger limits) :k1 (w "a") 0)
        l (ledger/settle l :k1 "ling-1" "for a" 1)
        l (assoc l :inflight {:k2 [(w "b")] :k3 [(w "c")]})
        [l' o] (admit* l :k4 (w "d") 2)]
    (is (= :full o))
    (is (= "for a" (:m (first (second (ledger/take-for l' "a" 4 10000 2)))))
        "a refused enqueue does not destroy another caller's parked digest")))

(deftest parked-digests-expire
  (let [l (ledger/empty-ledger {:ready-ttl-ms 100})
        [l] (admit* l :k (w "a") 0)
        l (ledger/settle l :k "ling-1" "old" 0)]
    (is (= 1 (ledger/pending-count l)))
    (is (nil? (second (ledger/take-for l "a" 4 10000 101))))
    (testing "expiry also frees the cap on the next admit"
      (let [[l'] (admit* l :k2 (w "b") 101)]
        (is (= 1 (ledger/pending-count l')))))))

(deftest a-caller-keeps-at-most-max-per-caller-parked
  (let [l (reduce (fn [l i]
                    (let [[l] (admit* l i (w "a") i)]
                      (ledger/settle l i "ling" (str "d" i) i)))
                  (ledger/empty-ledger {:max-per-caller 2})
                  (range 5))]
    (is (= ["d3" "d4"] (mapv :m (second (ledger/take-for l "a" 10 100000 5)))))))

(deftest take-respects-max-chars-but-always-takes-one
  (let [l (reduce (fn [l i]
                    (let [[l] (admit* l i (w "a") i)]
                      (ledger/settle l i "ling" (apply str (repeat 50 "x")) i)))
                  (ledger/empty-ledger)
                  (range 3))
        [l taken] (ledger/take-for l "a" 10 10 3)]
    (is (= 1 (count taken)) "an oversized first entry still goes out alone")
    (is (= 2 (ledger/pending-count l)))))

(deftest abandoning-drops-the-key-without-parking
  (let [[l] (admit* (ledger/empty-ledger) :k (w "a") 0)
        l (ledger/abandon l :k)]
    (is (zero? (ledger/pending-count l)))
    (is (nil? (second (ledger/take-for l "a" 4 10000 0))))))

(deftest a-blank-caller-takes-nothing
  (is (nil? (second (ledger/take-for (ledger/empty-ledger) "" 4 10000 0)))))
