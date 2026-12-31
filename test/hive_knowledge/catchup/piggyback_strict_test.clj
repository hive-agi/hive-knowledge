;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(ns hive-knowledge.catchup.piggyback-strict-test
  "STRICT explicit-budget selection: the catchup provider honours a response
   allowance the host has already partly spent.

   The host (hive-mcp `wrap-handler-piggybacks`) hands catchup whatever is left
   of one shared response allowance. Before strict mode the provider counted
   body chars only and always delivered its first candidate, so a block bigger
   than the remainder rode anyway and the host had to buffer it on its side.
   These tests pin the replacement: wire-costed, defer-whole, and never wedge."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.set :as set]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-knowledge.catchup.piggyback :as pb]
            [hive-knowledge.catchup.piggyback-rank :as rank]))

(use-fixtures :each (fn [f] (pb/reset-all!) (f) (pb/reset-all!)))

(def ^:private blocks
  {:synthesis   (apply str (repeat 1200 "s"))
   :kg-insights (apply str (repeat 1900 "k"))
   :context     (apply str (repeat 6800 "c"))})

;; The delimiter overhead of "\n\n---TAG---\n" + "\n---/TAG---" is 2*len(tag)+13... pinned
;; by golden below rather than by arithmetic in the test.
(deftrifecta wire-size-law
  hive-knowledge.catchup.piggyback-rank/wire-size
  {:golden-path "test/golden/catchup/piggyback-wire-size.edn"
   :apply? true
   :cases {:string-body   [:synthesis "abc"]
           :empty-body    [:context ""]
           :edn-body      [:kg-insights {:a 1}]
           :kebab-tag     [:kg-insights "x"]}
   :gen (gen/tuple (gen/elements [:synthesis :kg-insights :context])
                   gen/string-alphanumeric)
   :pred (fn [n] (and (integer? n) (pos? n)))
   :num-tests 40
   :mutations [["body-only" (fn [_ body] (count (str body)))]
               ["no-closing-delimiter" (fn [category body]
                                         (+ (count (name category)) (count (str body)) 8))]]})

(deftest wire-size-exceeds-body-by-the-delimiters
  (testing "35 delimiter chars around a 3-char SYNTHESIS body"
    (is (= 38 (rank/wire-size :synthesis "abc"))))
  (testing "a non-string body is costed as the pr-str the host appends"
    (is (= (rank/wire-size :context (pr-str {:a 1}))
           (rank/wire-size :context {:a 1})))))

(deftest strict-defers-an-oversized-first-candidate
  (testing "the legacy rule delivers it anyway; strict leaves it buffered"
    (let [legacy (rank/select blocks {:char-budget 500})
          strict (rank/select blocks {:char-budget 500 :strict? true})]
      (is (seq (:deliver legacy)) "legacy: first candidate rides despite the budget")
      (is (empty? (:deliver strict)) "strict: nothing fits 500 chars, nothing rides")
      (is (= blocks (:defer strict)) "and the whole buffer is retained"))))

(deftest strict-never-exceeds-the-budget-on-the-wire
  (doseq [budget [100 1300 3200 5000 9500 20000]]
    (let [{:keys [deliver]} (rank/select blocks {:char-budget budget :strict? true})
          wire (reduce + (map (fn [[k v]] (rank/wire-size k v)) deliver))]
      (is (<= wire budget) (str "wire " wire " within budget " budget)))))

(deftest strict-costs-delimiters-the-legacy-count-ignores
  (testing "a body that fits by chars but not by wire is deferred"
    (let [body (apply str (repeat 1000 "x"))
          fits-body-only (rank/select {:synthesis body} {:char-budget 1000})
          strict (rank/select {:synthesis body} {:char-budget 1000 :strict? true})]
      (is (= [:synthesis] (keys (:deliver fits-body-only))))
      (is (empty? (:deliver strict)) "1000 body chars + delimiters > 1000"))))

(deftest strict-select-is-still-a-partition
  (doseq [budget [1 500 4000 100000]
          ceiling [nil 200 100000]]
    (let [{:keys [deliver defer]} (rank/select blocks {:char-budget budget
                                                       :strict? true
                                                       :ceiling ceiling})]
      (is (= blocks (merge deliver defer)) "lossless")
      (is (empty? (set/intersection (set (keys deliver)) (set (keys defer))))))))

(deftest a-block-larger-than-the-ceiling-rides-alone
  (testing "waiting cannot help a block no response can ever hold"
    (let [{:keys [deliver defer]}
          (rank/select {:context (apply str (repeat 9000 "x"))}
                       {:char-budget 100 :strict? true :ceiling 4000})]
      (is (= [:context] (keys deliver)))
      (is (empty? defer))))
  (testing "but a block that fits the ceiling waits for room instead"
    (let [{:keys [deliver defer]}
          (rank/select {:context (apply str (repeat 3000 "x"))}
                       {:char-budget 100 :strict? true :ceiling 4000})]
      (is (empty? deliver))
      (is (= [:context] (keys defer))))))

(deftest non-strict-select-is-unchanged
  (testing "strict? absent or false is the legacy contract"
    (is (= (rank/select blocks {:char-budget 500})
           (rank/select blocks {:char-budget 500 :strict? false :ceiling 10})))))

(deftest strict-drain-keeps-the-deferred-block-for-a-roomier-response
  (testing "through the real buffer: tight response defers, roomy response delivers"
    (pb/enqueue! "strict" {:context (apply str (repeat 3000 "x"))})
    (is (nil? (pb/drain! "strict" {:char-budget 500 :strict? true :ceiling 32000}))
        "no room: nothing delivered")
    (let [got (pb/drain! "strict" {:char-budget 4000 :strict? true :ceiling 32000})]
      (is (= [:context] (keys got)) "the block was retained and rides when there is room"))
    (is (nil? (pb/drain! "strict" {:char-budget 4000 :strict? true})) "and is then gone")))
