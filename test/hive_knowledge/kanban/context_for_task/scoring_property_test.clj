;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.kanban.context-for-task.scoring-property-test
  "Property-based tests for the pure scoring layer.

   The scoring namespace is referentially transparent — every assertion
   here is a pure invariant. No I/O, no with-redefs, no fixtures."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-knowledge.kanban.context-for-task.scoring :as scoring]))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-word
  "Lowercased ASCII word, length 1-12."
  (gen/fmap str/join
            (gen/vector (gen/fmap char (gen/choose 97 122)) 1 12)))

(def gen-text
  "Whitespace-joined word stream."
  (gen/fmap #(str/join " " %) (gen/vector gen-word 0 30)))

(def gen-keywords
  "A vector of distinct lowercased words (post-stop-word filter)."
  (gen/fmap (fn [ws]
              (->> ws
                   (remove scoring/stop-words)
                   (remove #(< (count %) 3))
                   distinct
                   vec))
            (gen/vector gen-word 0 20)))

(def gen-memory-hit
  (gen/let [id      gen/string-alphanumeric
            t       (gen/elements [:note :decision :convention :axiom])
            tags    (gen/vector gen/string-alphanumeric 0 5)
            preview gen-text
            dist    (gen/double* {:min 0.0 :max 2.0 :NaN? false :infinite? false})]
    {:id id :type t :tags tags :preview preview :distance dist}))

;; =============================================================================
;; extract-keywords
;; =============================================================================

(defspec extract-keywords-shape 100
  (prop/for-all [title       gen-text
                 description gen-text]
    (let [{:keys [keywords file-paths tags]}
          (scoring/extract-keywords title description)]
      (and (vector? keywords)
           (vector? file-paths)
           (vector? tags)
           (every? string? keywords)
           (every? string? file-paths)
           (every? string? tags)))))

(defspec extract-keywords-no-stop-words 100
  (prop/for-all [title       gen-text
                 description gen-text]
    (let [{:keys [keywords]} (scoring/extract-keywords title description)]
      (every? #(not (contains? scoring/stop-words %)) keywords))))

(defspec extract-keywords-min-length 100
  (prop/for-all [title       gen-text
                 description gen-text]
    (let [{:keys [keywords]} (scoring/extract-keywords title description)]
      (every? #(>= (count %) 3) keywords))))

(defspec extract-keywords-distinct 100
  (prop/for-all [title       gen-text
                 description gen-text]
    (let [{:keys [keywords]} (scoring/extract-keywords title description)]
      (= (count keywords) (count (distinct keywords))))))

(deftest extract-keywords-empty
  (testing "Empty inputs yield empty vectors"
    (let [{:keys [keywords file-paths tags]} (scoring/extract-keywords "" "")]
      (is (= [] keywords))
      (is (= [] file-paths))
      (is (= [] tags))))
  (testing "Nil description tolerated"
    (let [{:keys [keywords]} (scoring/extract-keywords "title" nil)]
      (is (vector? keywords)))))

;; =============================================================================
;; keyword-overlap-score
;; =============================================================================

(defspec overlap-score-bounded 200
  (prop/for-all [keywords gen-keywords
                 text     gen-text]
    (let [s (scoring/keyword-overlap-score keywords text)]
      (and (>= s 0.0) (<= s 1.0)))))

(defspec overlap-score-empty-zero 50
  (prop/for-all [text gen-text]
    (zero? (scoring/keyword-overlap-score [] text))))

(defspec overlap-score-blank-zero 50
  (prop/for-all [keywords gen-keywords]
    (zero? (scoring/keyword-overlap-score keywords "   "))))

(deftest overlap-score-perfect-match
  (testing "All keywords present in text → score == 1.0"
    (is (== 1.0 (scoring/keyword-overlap-score ["alpha" "beta"] "alpha beta gamma")))))

(deftest overlap-score-no-match
  (testing "No keyword present → score == 0.0"
    (is (zero? (scoring/keyword-overlap-score ["alpha" "beta"] "xxx yyy")))))

;; =============================================================================
;; merge-and-rank
;; =============================================================================

(defspec merge-and-rank-shape 50
  (prop/for-all [hits     (gen/vector gen-memory-hit 0 10)
                 keywords gen-keywords]
    (let [{:keys [entries kg-node-ids]} (scoring/merge-and-rank hits nil keywords)]
      (and (vector? entries)
           (vector? kg-node-ids)
           (every? #(contains? % :score) entries)
           (every? #(contains? % :id) entries)))))

(defspec merge-and-rank-sorted-desc 50
  (prop/for-all [hits     (gen/vector gen-memory-hit 0 10)
                 keywords gen-keywords]
    (let [{:keys [entries]} (scoring/merge-and-rank hits nil keywords)
          scores (mapv :score entries)]
      (= scores (vec (reverse (sort scores)))))))

(defspec merge-and-rank-kg-ids-distinct 50
  (prop/for-all [hits     (gen/vector gen-memory-hit 0 10)
                 enrich-ids (gen/vector gen/string-alphanumeric 0 5)
                 keywords gen-keywords]
    (let [{:keys [kg-node-ids]} (scoring/merge-and-rank
                                 hits {:kg-node-ids enrich-ids} keywords)]
      (= kg-node-ids (vec (distinct kg-node-ids))))))

;; =============================================================================
;; render-summary
;; =============================================================================

(defspec render-summary-bounded 50
  (prop/for-all [title    gen-text
                 entries  (gen/vector gen-memory-hit 0 8)
                 kg-ids   (gen/vector gen/string-alphanumeric 0 12)]
    (<= (count (scoring/render-summary title entries kg-ids))
        scoring/max-output-chars)))

(defspec render-summary-string 50
  (prop/for-all [title    gen-text
                 entries  (gen/vector gen-memory-hit 0 8)
                 kg-ids   (gen/vector gen/string-alphanumeric 0 12)]
    (string? (scoring/render-summary title entries kg-ids))))

(deftest render-summary-includes-title
  (testing "Output contains the task title"
    (let [s (scoring/render-summary "MyTask" [] [])]
      (is (str/includes? s "MyTask")))))
