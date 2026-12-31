;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.memory.search-ranking-test
  "The order of an enriched search answer, and what may be left out of it.

   The rows are the ones `memory search` answers: an id and at most 120
   characters of the entry's first line."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-knowledge.memory.search-ranking :as ranking]))

(defn- row [id title] {:id id :type "note" :title title})

(defn- ids [rows] (mapv :id rows))

(defn- tagged [id & tags] (assoc (row id id) :matched-tags (vec tags)))

(deftest rows-with-the-same-opening-are-different-results
  (let [rows [(row "old" "The author of Hard Times is Charles Dickens")
              (row "new" "The author of Hard Times is Martin Luther King Jr.")
              (row "other" "The author of Emma is Jane Austen")]]
    (is (= rows (ranking/distinct-entries rows)))))

(deftest an-update-that-differs-by-one-word-stays
  (testing "a title cannot tell a copy from an update, so neither is dropped"
    (let [rows [(row "old" "hive-mcp release line runs on version 1.19.1 since the December cut")
                (row "new" "hive-mcp release line runs on version 1.21.3 since the December cut")]]
      (is (= rows (ranking/distinct-entries rows))))))

(deftest the-same-entry-twice-is-one-row-at-its-best-rank
  (is (= [(row "a" "first") (row "b" "b")]
         (ranking/distinct-entries [(row "a" "first") (row "b" "b") (row "a" "again")])))
  (testing "rows without an id are never merged"
    (is (= 2 (count (ranking/distinct-entries [{:title "x"} {:title "x"}]))))))

(deftest tag-hits-have-one-order
  (is (= ["20261223-b" "20261224-c" "20261222-a"]
         (mapv first (ranking/rank-tag-hits {"20261222-a" #{"x"}
                                             "20261224-c" #{"x"}
                                             "20261223-b" #{"x" "y"}})))
      "more matched tags first, then the newer id"))

(deftest added-rows-follow-the-store
  (testing "with free places every store row comes first"
    (is (= ["s1" "s2" "c" "g" "k"]
           (ids (ranking/arrange {:store  [(row "s1" "") (row "s2" "")]
                                  :tagged [(tagged "g" "design") (tagged "c" "stratified-design")]
                                  :linked [(row "k" "")]
                                  :limit  10})))))
  (testing "in a full answer a compound-tag hit takes the last place only"
    (is (= ["s1" "s2" "s3" "s4" "c1"]
           (ids (ranking/arrange {:store  (mapv #(row (str "s" %) "") (range 1 6))
                                  :tagged [(tagged "c1" "a-b") (tagged "c2" "a-b")]
                                  :linked [(row "k" "")]
                                  :limit  5})))))
  (testing "the best store row is never displaced"
    (is (= ["s1"] (ids (ranking/arrange {:store  [(row "s1" "")]
                                         :tagged [(tagged "c" "a-b")]
                                         :linked []
                                         :limit  1}))))))

(def ^:private gen-answer
  (gen/let [n (gen/choose 0 40)
            t (gen/choose 0 15)
            k (gen/choose 0 15)
            limit (gen/choose 0 40)
            tags (gen/vector (gen/elements ["a-b" "word"]) t)]
    {:store  (mapv #(row (str "s" %) "") (range n))
     :tagged (vec (map-indexed #(tagged (str "t" %1) %2) tags))
     :linked (mapv #(row (str "k" %) "") (range k))
     :limit  limit}))

(defspec the-store-order-holds-at-every-size 300
  (prop/for-all [{:keys [store limit] :as in} gen-answer]
    (let [out      (ids (ranking/arrange in))
          from-store (filterv (set (ids store)) out)]
      (and (<= (count out) limit)
           (= (count out) (count (distinct out)))
           (= from-store (vec (take (count from-store) (ids store))))
           (>= (count from-store)
               (min (count store) (- limit (ranking/reserved-places limit))))))))
