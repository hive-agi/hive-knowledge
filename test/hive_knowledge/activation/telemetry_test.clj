;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.activation.telemetry-test
  "Conversion: was an OFFERED memory ever fetched?

   The assertions worth reading are the two that keep the number honest. The
   baseline must survive a re-offer, or conversion is measured against a moving
   target. And a store that cannot answer must report UNKNOWN rather than
   contribute a zero, or an outage reads as a verdict on the frontier."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-knowledge.activation.telemetry :as tel]))

(use-fixtures :each (fn [t] (tel/reset!) (t) (tel/reset!)))

(defn lookup-of
  "A store-access lookup over a plain map. Absent id answers nil, which is what
   the real one does for an entry the store cannot produce."
  [m]
  (fn [id] (get m id)))

;; =============================================================================
;; The baseline
;; =============================================================================

(deftest the-first-offer-sets-the-baseline-and-later-offers-do-not-move-it
  (testing "a re-offer must not reset the thing conversion is measured against"
    (tel/record-offers! "c1" 5 [{:id "a" :access 3}])
    (tel/record-offers! "c2" 9 [{:id "a" :access 99}])
    (let [row (get (tel/snapshot) "a")]
      (is (= 3 (:access-at-first-offer row)))
      (is (= 5 (:first-turn row)) "the first turn is kept too")
      (is (= 2 (:offers row)))
      (is (= #{"c1" "c2"} (:callers row))))))

(deftest a-proposal-with-no-access-count-records-no-baseline
  (testing "and is therefore reported unknown, not converted and not failed"
    (tel/record-offers! "c1" 1 [{:id "no-base"}])
    (is (nil? (:access-at-first-offer (get (tel/snapshot) "no-base"))))
    (is (:unknown? (first (tel/conversion-report (lookup-of {"no-base" 7})))))))

(deftest an-id-less-proposal-is-ignored
  (tel/record-offers! "c1" 1 [{:access 4} nil {:id "real" :access 0}])
  (is (= ["real"] (keys (tel/snapshot)))))

;; =============================================================================
;; Conversion
;; =============================================================================

(deftest converted-means-the-access-count-rose-after-the-offer
  (tel/record-offers! "c1" 1 [{:id "read" :access 3}
                              {:id "ignored" :access 0}])
  (let [by-id (into {} (map (juxt :id identity))
                    (tel/conversion-report (lookup-of {"read" 4 "ignored" 0})))]
    (is (true? (:converted? (get by-id "read"))))
    (is (false? (:converted? (get by-id "ignored"))))
    (is (= 3 (:access-at-first-offer (get by-id "read"))))
    (is (= 4 (:access-now (get by-id "read"))))))

(deftest an-equal-count-is-not-a-conversion
  (testing "strictly greater: an entry read BEFORE the offer must not count"
    (tel/record-offers! "c1" 1 [{:id "x" :access 7}])
    (is (false? (:converted? (first (tel/conversion-report (lookup-of {"x" 7}))))))))

(deftest unconverted-rows-sort-first
  (testing "the report is read to find what is NOT landing"
    (tel/record-offers! "c1" 1 [{:id "read" :access 0} {:id "cold" :access 0}])
    (is (= ["cold" "read"]
           (mapv :id (tel/conversion-report (lookup-of {"read" 5 "cold" 0})))))))

;; =============================================================================
;; Honesty of the rate
;; =============================================================================

(deftest the-rate-is-over-MEASURABLE-rows-only
  (tel/record-offers! "c1" 1 [{:id "read" :access 0}
                              {:id "cold" :access 0}
                              {:id "no-base"}])
  (let [s (tel/summary (lookup-of {"read" 1 "cold" 0 "no-base" 9}))]
    (is (= 3 (:offered-ids s)))
    (is (= 2 (:measurable s)))
    (is (= 1 (:unknown s)))
    (is (= 1 (:converted s)))
    (is (= 0.5 (:rate s)) "one of TWO measurable, not one of three")))

(deftest a-store-that-cannot-answer-yields-nil-not-zero
  (testing "an outage must not read as a verdict on the frontier"
    (tel/record-offers! "c1" 1 [{:id "a" :access 0} {:id "b" :access 0}])
    (let [s (tel/summary (constantly nil))]
      (is (nil? (:rate s)))
      (is (= 2 (:unknown s)))
      (is (zero? (:measurable s))))))

(deftest an-empty-ledger-summarizes-without-dividing-by-zero
  (let [s (tel/summary (constantly 1))]
    (is (zero? (:offered-ids s)))
    (is (nil? (:rate s)))))

(deftest total-offers-counts-offers-not-ids
  (tel/record-offers! "c1" 1 [{:id "a" :access 0}])
  (tel/record-offers! "c1" 2 [{:id "a" :access 0}])
  (tel/record-offers! "c1" 3 [{:id "b" :access 0}])
  (is (= 3 (:total-offers (tel/summary (constantly 0)))))
  (is (= 2 (:offered-ids (tel/summary (constantly 0))))))

;; =============================================================================
;; Totality
;; =============================================================================

(deftest store-access-lookup-never-throws
  (testing "with no store configured every id answers nil, which reads unknown"
    (let [f (tel/store-access-lookup)]
      (is (nil? (f "anything"))))))
