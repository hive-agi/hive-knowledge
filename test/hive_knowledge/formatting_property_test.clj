;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.formatting-property-test
  "Property-based tests for extracted formatting & predicate functions.

   Covers:
   - crystal.synthesis/format-memory-entry-line
   - crystal.synthesis/format-entry-preview-line
   - catchup.insights/format-synthetic-summary
   - kanban.milestone/has-milestone-tag?"
  (:require [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.string :as str]
            [hive-test.generators.core :as gen-core]
            [hive-knowledge.crystal.synthesis :as synthesis]
            [hive-knowledge.catchup.insights :as insights]
            [hive-knowledge.kanban.milestone :as milestone]))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-memory-type
  (gen/elements ["axiom" "decision" "convention" "snippet" "note" "plan"]))

(def gen-tag
  (gen/fmap #(str "tag-" %) gen/string-alphanumeric))

(def gen-content-string
  "Generator for content strings of varying length."
  (gen/fmap #(apply str %) (gen/vector gen/char-alphanumeric 0 300)))

;; =============================================================================
;; format-memory-entry-line — structure invariants
;; =============================================================================

(defspec format-memory-entry-line-starts-with-dash 200
  (prop/for-all [id gen-core/gen-non-blank-string
                 typ gen-memory-type
                 content gen-content-string]
    (str/starts-with?
     (synthesis/format-memory-entry-line {:id id :type typ :content content})
     "- [")))

(defspec format-memory-entry-line-contains-id 200
  (prop/for-all [id gen-core/gen-non-blank-string
                 typ gen-memory-type
                 content gen-content-string]
    (str/includes?
     (synthesis/format-memory-entry-line {:id id :type typ :content content})
     id)))

(defspec format-memory-entry-line-contains-type 200
  (prop/for-all [id gen-core/gen-non-blank-string
                 typ gen-memory-type
                 content gen-content-string]
    (str/includes?
     (synthesis/format-memory-entry-line {:id id :type typ :content content})
     typ)))

(defspec format-memory-entry-line-nil-id-shows-question 100
  (prop/for-all [typ gen-memory-type
                 content gen-content-string]
    (str/includes?
     (synthesis/format-memory-entry-line {:type typ :content content})
     "[?]")))

(defspec format-memory-entry-line-nil-type-shows-question 100
  (prop/for-all [id gen-core/gen-non-blank-string
                 content gen-content-string]
    (str/includes?
     (synthesis/format-memory-entry-line {:id id :content content})
     "(?)")))

;; =============================================================================
;; format-entry-preview-line — truncation & structure
;; =============================================================================

(defspec format-entry-preview-line-max-150-chars-content 200
  (prop/for-all [id gen-core/gen-non-blank-string
                 content (gen/fmap #(apply str %)
                                   (gen/vector gen/char-alphanumeric 0 500))]
    (let [line (synthesis/format-entry-preview-line {:id id :content content})
          ;; Extract the content portion after "- [id] "
          prefix (str "- [" id "] ")
          body (subs line (count prefix))]
      (<= (count body) 150))))

(defspec format-entry-preview-line-uses-preview-fallback 100
  (prop/for-all [id gen-core/gen-non-blank-string
                 preview gen-core/gen-non-blank-string]
    (let [line (synthesis/format-entry-preview-line {:id id :preview preview})]
      (or (str/includes? line preview)
          ;; truncated
          (str/includes? line (subs preview 0 (min 150 (count preview))))))))

(defspec format-entry-preview-line-uses-P-fallback 100
  (prop/for-all [id gen-core/gen-non-blank-string
                 p gen-core/gen-non-blank-string]
    (let [line (synthesis/format-entry-preview-line {:id id :P p})]
      (or (str/includes? line p)
          (str/includes? line (subs p 0 (min 150 (count p))))))))

;; =============================================================================
;; format-synthetic-summary — field mapping
;; =============================================================================

(defspec format-synthetic-summary-maps-id 200
  (prop/for-all [id gen-core/gen-non-blank-string
                 typ (gen/elements [:semantic-cluster :co-access :temporal])
                 label gen-core/gen-non-blank-string
                 members (gen/vector gen-core/gen-non-blank-string 0 10)
                 conf (gen/double* {:min 0.0 :max 1.0
                                    :NaN? false :infinite? false})]
    (let [raw {:kg-synthetic/id id
               :kg-synthetic/type typ
               :kg-synthetic/label label
               :kg-synthetic/members members
               :kg-synthetic/confidence conf}
          result (insights/format-synthetic-summary raw)]
      (and (= id (:id result))
           (= (name typ) (:type result))
           (= label (:label result))
           (= (count members) (:members result))
           (= conf (:confidence result))))))

(defspec format-synthetic-summary-nil-id-falls-back-to-db-id 100
  (prop/for-all [db-id gen/pos-int]
    (let [result (insights/format-synthetic-summary {:db/id db-id})]
      (= db-id (:id result)))))

(defspec format-synthetic-summary-nil-members-counts-zero 100
  (prop/for-all [id gen-core/gen-non-blank-string]
    (let [result (insights/format-synthetic-summary {:kg-synthetic/id id})]
      (= 0 (:members result)))))

;; =============================================================================
;; has-milestone-tag? — predicate correctness
;; =============================================================================

(defspec has-milestone-tag-true-when-present 200
  (prop/for-all [other-tags (gen/vector gen-tag 0 5)]
    (true? (milestone/has-milestone-tag?
            {:tags (conj other-tags "milestone")}))))

(defspec has-milestone-tag-false-when-absent 200
  (prop/for-all [tags (gen/vector (gen/such-that
                                   #(not= "milestone" %)
                                   gen-tag
                                   100)
                                  0 5)]
    (false? (milestone/has-milestone-tag? {:tags tags}))))

(defspec has-milestone-tag-false-for-empty-tags 100
  (prop/for-all [_ gen/boolean]
    (and (false? (milestone/has-milestone-tag? {:tags []}))
         (false? (milestone/has-milestone-tag? {}))
         (false? (milestone/has-milestone-tag? {:tags nil})))))

(defspec has-milestone-tag-keyword-does-not-match 100
  (prop/for-all [other-tags (gen/vector gen-tag 0 3)]
    ;; (str :milestone) → ":milestone", NOT "milestone" — no match.
    ;; Tags in Chroma are always strings. This tests the boundary.
    (false? (milestone/has-milestone-tag?
             {:tags (conj other-tags :milestone)}))))
