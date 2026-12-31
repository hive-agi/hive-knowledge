(ns hive-knowledge.catchup.grounding-test
  "Tests for grounding freshness functions.

   Paradigms:
   1. Unit: age computation and warning generation
   2. Property-based: warning generation invariants"
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-knowledge.catchup.resolve :as resolve]
            [hive-knowledge.catchup.grounding :as grounding]))

;; =============================================================================
;; Generators
;; =============================================================================

;; NOTE: every generated entry carries :source-file. Groundability is a
;; PRECONDITION of the grounding contract — the writer can only ground entries
;; that expose a source anchor — so the generators must satisfy it for the
;; staleness properties below to be about staleness at all.

(def gen-grounded-entry
  "Generator for groundable entries with grounded-at timestamps."
  (gen/let [id (gen/fmap #(str "entry-" %) gen/uuid)
            content gen/string-alphanumeric
            ;; grounded 0-30 days ago
            days-ago (gen/choose 0 30)]
    (let [grounded-at (.toString (.minus (java.time.Instant/now)
                                          (java.time.Duration/ofDays days-ago)))]
      {:id id :type :decision :content content
       :source-file "/src/x.clj" :grounded-at grounded-at})))

(def gen-never-grounded-entry
  "Generator for groundable entries that were never grounded."
  (gen/let [id (gen/fmap #(str "entry-" %) gen/uuid)
            content gen/string-alphanumeric
            grounded-at (gen/elements [nil "" "  "])]
    {:id id :type :convention :content content
     :source-file "/src/x.clj" :grounded-at grounded-at}))

(def gen-ungroundable-entry
  "Generator for prose entries with no source anchor — never warnable."
  (gen/let [id (gen/fmap #(str "entry-" %) gen/uuid)
            content gen/string-alphanumeric
            source-file (gen/elements [nil "" "  "])]
    {:id id :type :decision :content content :source-file source-file}))

(def gen-any-entry
  (gen/one-of [gen-grounded-entry gen-never-grounded-entry gen-ungroundable-entry]))

;; =============================================================================
;; Unit Tests: entry-grounding-age-days
;; =============================================================================

(deftest age-nil-grounded-at-test
  (testing "nil grounded-at returns nil"
    (is (nil? (grounding/entry-grounding-age-days {:id "1"})))))

(deftest age-blank-grounded-at-test
  (testing "blank grounded-at returns nil"
    (is (nil? (grounding/entry-grounding-age-days {:grounded-at ""})))))

(deftest age-recent-grounded-at-test
  (testing "recently grounded entry returns 0 days"
    (let [now (.toString (java.time.Instant/now))]
      (is (= 0 (grounding/entry-grounding-age-days {:grounded-at now}))))))

(deftest age-old-grounded-at-test
  (testing "entry grounded 10 days ago returns 10"
    (let [ten-days-ago (.toString (.minus (java.time.Instant/now)
                                           (java.time.Duration/ofDays 10)))]
      (is (= 10 (grounding/entry-grounding-age-days {:grounded-at ten-days-ago}))))))

(deftest age-metadata-nested-test
  (testing "grounded-at can be nested under :metadata"
    (let [now (.toString (java.time.Instant/now))]
      (is (= 0 (grounding/entry-grounding-age-days {:metadata {:grounded-at now}}))))))

(deftest age-invalid-string-test
  (testing "unparseable grounded-at returns nil"
    (is (nil? (grounding/entry-grounding-age-days {:grounded-at "not-a-date"})))))

;; =============================================================================
;; Unit Tests: entry->grounding-warning
;; =============================================================================

(deftest warning-never-grounded-test
  (testing "groundable never-grounded entry produces warning"
    (let [w (grounding/entry->grounding-warning {:id "abc" :type :decision :content "some decision"
                                                 :source-file "/x.clj"} 7)]
      (is (some? w))
      (is (true? (:never-grounded? w)))
      (is (= "abc" (:id w)))
      (is (= "decision" (:type w))))))

;; -----------------------------------------------------------------------------
;; Groundability precondition: the writer (hive-mcp.knowledge-graph.grounding)
;; can only ever ground an entry that exposes a source anchor. Warning that a
;; prose memory is "never grounded" is a warning about work no code can do.
;; -----------------------------------------------------------------------------

(deftest ungroundable-entry-produces-no-warning-test
  (testing "an entry with no source anchor is not groundable => no stale warning"
    (is (nil? (grounding/entry->grounding-warning
               {:id "prose-1" :type :decision :content "we chose datahike"} 7)))
    (is (nil? (grounding/entry->grounding-warning
               {:id "prose-2" :type :convention :content "c" :source-file ""} 7)))))

(deftest groundable-never-grounded-still-warns-test
  (testing "an entry WITH a source anchor and no grounded-at still warns"
    (let [w (grounding/entry->grounding-warning
             {:id "code-1" :type :decision :content "c" :source-file "/x.clj"} 7)]
      (is (some? w))
      (is (true? (:never-grounded? w))))))

(deftest groundable-via-nested-metadata-test
  (testing "source anchor nested under :metadata also counts as groundable"
    (is (some? (grounding/entry->grounding-warning
                {:id "code-2" :type :decision :content "c"
                 :metadata {:source-file "/x.clj"}} 7)))))

(deftest entry-groundable?-test
  (testing "groundability is exactly 'has a non-blank source anchor'"
    (is (true? (grounding/entry-groundable? {:source-file "/x.clj"})))
    (is (true? (grounding/entry-groundable? {:metadata {:source-file "/x.clj"}})))
    (is (false? (grounding/entry-groundable? {:source-file "   "})))
    (is (false? (grounding/entry-groundable? {:content "prose"})))))

(deftest warning-fresh-entry-no-warning-test
  (testing "recently grounded entry produces no warning"
    (let [now (.toString (java.time.Instant/now))
          w (grounding/entry->grounding-warning
             {:id "x" :type :convention :content "c" :grounded-at now} 7)]
      (is (nil? w)))))

(deftest warning-stale-entry-produces-warning-test
  (testing "entry grounded >7 days ago produces warning"
    (let [old (.toString (.minus (java.time.Instant/now) (java.time.Duration/ofDays 10)))
          w (grounding/entry->grounding-warning
             {:id "y" :type :decision :content "old decision"
              :source-file "/x.clj" :grounded-at old} 7)]
      (is (some? w))
      (is (false? (:never-grounded? w)))
      (is (= 10 (:age-days w))))))

(deftest warning-preview-truncated-test
  (testing "preview is truncated to 60 chars"
    (let [long-content (apply str (repeat 100 "x"))
          w (grounding/entry->grounding-warning {:id "z" :type :note :content long-content
                                                 :source-file "/x.clj"} 7)]
      (is (= 60 (count (:preview w)))))))

;; =============================================================================
;; Unit Tests: check-grounding-freshness report shape
;; =============================================================================

(deftest freshness-report-does-not-count-ungroundable-as-stale-test
  (testing "a store of pure prose reports 0 checked / 0 stale / N ungroundable,
            not the 'everything is stale' lie"
    (with-redefs [resolve/resolve! (constantly
                                    (fn [& _]
                                      [{:id "p1" :type :decision :content "prose a"}
                                       {:id "p2" :type :decision :content "prose b"}]))]
      (let [r (grounding/check-grounding-freshness "proj")]
        (is (= 0 (:total-checked r)))
        (is (= 0 (:stale-count r)))
        (is (= 4 (:ungroundable-count r)))
        (is (empty? (:stale-entries r)))))))

(deftest freshness-report-counts-groundable-stale-entries-test
  (testing "groundable + never-grounded entries are still counted and reported"
    (with-redefs [resolve/resolve! (constantly
                                    (fn [& _]
                                      [{:id "c1" :type :decision :content "c"
                                        :source-file "/x.clj"}
                                       {:id "p1" :type :decision :content "prose"}]))]
      (let [r (grounding/check-grounding-freshness "proj")]
        ;; 2 groundable (one per query call), 2 ungroundable
        (is (= 2 (:total-checked r)))
        (is (= 2 (:stale-count r)))
        (is (= 2 (:ungroundable-count r)))
        (is (every? :never-grounded? (:stale-entries r)))))))

;; =============================================================================
;; Property-Based Tests
;; =============================================================================

(defspec never-grounded-always-warns 200
  (prop/for-all [entry gen-never-grounded-entry]
    (let [w (grounding/entry->grounding-warning entry 7)]
      (and (some? w) (true? (:never-grounded? w))))))

(defspec ungroundable-never-warns 200
  (prop/for-all [entry gen-ungroundable-entry]
    (nil? (grounding/entry->grounding-warning entry 7))))

(defspec warning-always-has-required-keys 200
  (prop/for-all [entry gen-any-entry]
    (let [w (grounding/entry->grounding-warning entry 7)]
      (or (nil? w)
          (and (contains? w :id)
               (contains? w :type)
               (contains? w :never-grounded?)
               (contains? w :preview))))))

(defspec age-is-non-negative-when-present 200
  (prop/for-all [entry gen-grounded-entry]
    (let [age (grounding/entry-grounding-age-days entry)]
      (or (nil? age) (>= age 0)))))

(defspec preview-never-exceeds-60-chars 200
  (prop/for-all [entry gen-any-entry]
    (let [w (grounding/entry->grounding-warning entry 7)]
      (or (nil? w)
          (<= (count (:preview w)) 60)))))
