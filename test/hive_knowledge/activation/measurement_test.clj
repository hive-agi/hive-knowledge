;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.activation.measurement-test
  "Offline report arithmetic. These are fixtures for pure functions, not a live
   traffic measurement and not evidence for tuning any rule."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.activation.measurement :as measurement]))

(def ^:private fixture
  "Frozen shapes copied from the report contracts, with synthetic values."
  {:frontier-rows [{:offers 2 :unknown? false :converted? true}
                   {:offers 1 :unknown? false :converted? false}
                   {:offers 3 :unknown? true :converted? false}]
   :drain-rows [{:offers 3 :delivered 1 :shelf-score 0.0}
                {:offers 1 :delivered 1 :shelf-score -2.0}]
   :commitment-rows [{:critical-atom-recall 1.0
                      :weighted-atom-recall 0.5
                      :round-trip-recoverability 1.0
                      :commitment-density 2.0
                      :withheld-by-class {:fact 1}}
                     {:critical-atom-recall nil
                      :weighted-atom-recall nil
                      :round-trip-recoverability 0.5
                      :commitment-density 4.0
                      :withheld-by-class {:fact 1 :rule 2}}]
   :rendered {:pins ["---MEMORY---\n{:batch [{:C \"four\"}]}"]
              :proposals ["---FRONTIER---\n[{:id \"synthetic\"}]" "abcd"]}})

(deftest frozen-rows-produce-frontier-and-drain-observations
  (let [result (measurement/report fixture)]
    (testing "offers are counted apart from offered-entry observations"
      (is (= {:observations 3
              :offers 6
              :measurable 2
              :unknown 1
              :converted 1
              :rate 0.5
              :interpretation :access-delta-upper-bound}
             (:frontier result))))
    (testing "drain and frontier observations are not conflated"
      (is (= 2 (get-in result [:drain :observations])))
      (is (= 4 (get-in result [:drain :offers])))
      (is (= 2 (get-in result [:drain :delivered])))
      (is (= 2.0 (get-in result [:drain :offer-per-delivery]))))
    (testing "per-drain metrics use only populations for which they exist"
      (is (= {:observations 2
              :worst-critical-atom-recall 1.0
              :mean-weighted-atom-recall 0.5
              :worst-round-trip-recoverability 0.5
              :mean-commitment-density 3.0
              :withheld-by-class {:fact 2 :rule 2}}
             (get-in result [:drain :commitment]))))))

(deftest no-measurable-frontier-row-means-a-nil-rate
  (testing "an unknown row is not an unconverted row"
    (is (nil? (:rate (measurement/frontier-summary
                      [{:offers 1 :unknown? true :converted? false}])))))
  (testing "an empty window has no conversion verdict"
    (is (nil? (get-in (measurement/report {}) [:frontier :rate]))))
  (testing "an inconsistent converted-and-unknown row stays unknown"
    (is (zero? (:converted (measurement/frontier-summary
                            [{:unknown? true :converted? true}]))))))

(deftest rendered-pin-and-proposal-costs-are-separate
  (let [rendered (:rendered fixture)
        result (:wire (measurement/report fixture))]
    (is (= {:observations 1
            :wire-chars (count (first (:pins rendered)))
            :mean-wire-chars (double (count (first (:pins rendered))))
            :max-wire-chars (count (first (:pins rendered)))}
           (:pins result)))
    (is (= {:observations 2
            :wire-chars (+ (count (first (:proposals rendered))) 4)
            :mean-wire-chars (/ (+ (count (first (:proposals rendered))) 4) 2.0)
            :max-wire-chars (count (first (:proposals rendered)))}
           (:proposals result)))
    (testing "the maximum is not the minimum"
      (is (= 34 (get-in result [:proposals :max-wire-chars]))))
    (testing "payload contents and identifiers never enter the report"
      (is (not (re-find #"synthetic|four" (pr-str result)))))))

(deftest empty-capture-stays-honest
  (let [result (measurement/report {})]
    (is (= {:observations 0 :wire-chars 0
            :mean-wire-chars nil :max-wire-chars nil}
           (get-in result [:wire :pins])))
    (is (nil? (get-in result [:drain :offer-per-delivery])))
    (is (nil? (get-in result [:drain :commitment :worst-critical-atom-recall])))
    (is (= :not-identified
           (get-in result [:interpretation :causal-contribution])))))

(deftest aggregation-does-not-mutate-the-capture
  (let [input {:frontier-rows (:frontier-rows fixture)
               :rendered {:pins (:pins (:rendered fixture))}}
        before (pr-str input)]
    (measurement/report input)
    (is (= before (pr-str input)))))
