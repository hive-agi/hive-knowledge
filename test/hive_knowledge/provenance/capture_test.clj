;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.provenance.capture-test
  "Pure function tests for provenance capture.

   All tests use inline source strings. No IO, no files — pure computation only."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.string :as str]
            [hive-knowledge.provenance.capture :as capture]))

;; =============================================================================
;; Mock Source Strings
;; =============================================================================

(def ^:private old-source
  "(ns my.example
  (:require [clojure.string :as str]))

(defn greet
  \"Says hello.\"
  [name]
  (str \"Hello, \" name))

(defn farewell
  [name]
  (str \"Goodbye, \" name))

(def config {:port 8080})")

(def ^:private new-source
  "(ns my.example
  (:require [clojure.string :as str]))

(defn greet
  \"Says hello with enthusiasm.\"
  [name]
  (str \"Hello, \" name \"!\"))

(defn welcome
  [name title]
  (str \"Welcome, \" title \" \" name))

(def config {:port 8080})")

(def ^:private brand-new-source
  "(ns brand.new
  (:require [clojure.set :as set]))

(defn alpha [x] (inc x))

(defn beta [x y] (+ x y))")

;; =============================================================================
;; structural-diff tests
;; =============================================================================

(deftest structural-diff-test
  (testing "both nil returns nil"
    (is (nil? (capture/structural-diff nil nil))))

  (testing "new file — all forms added"
    (let [diff (capture/structural-diff nil brand-new-source)]
      (is (seq (:added diff)))
      (is (empty? (:removed diff)))
      (is (empty? (:changed diff)))
      ;; file-outline includes the ns form as a named top-level form,
      ;; so the namespace itself appears alongside the defs.
      (is (= #{"brand.new" "alpha" "beta"} (set (map :name (:added diff)))))))

  (testing "deleted file — all forms removed"
    (let [diff (capture/structural-diff brand-new-source nil)]
      (is (empty? (:added diff)))
      (is (seq (:removed diff)))
      (is (empty? (:changed diff)))
      (is (= #{"brand.new" "alpha" "beta"} (set (map :name (:removed diff)))))))

  (testing "modified file — added, removed, and changed"
    (let [diff (capture/structural-diff old-source new-source)]
      ;; farewell removed, welcome added, greet changed
      (is (= #{"welcome"} (set (map :name (:added diff)))))
      (is (= #{"farewell"} (set (map :name (:removed diff)))))
      (is (= #{"greet"} (set (map :name (:changed diff))))))))

;; =============================================================================
;; structurally-significant? tests
;; =============================================================================

(deftest structurally-significant?-test
  (testing "nil diff is not significant"
    (is (false? (capture/structurally-significant? nil))))

  (testing "empty diff is not significant"
    (is (false? (capture/structurally-significant?
                 {:added [] :removed [] :changed []}))))

  (testing "diff with added forms is significant"
    (is (true? (capture/structurally-significant?
                {:added [{:name "foo" :type :defn :line 1}]
                 :removed []
                 :changed []})))))

;; =============================================================================
;; extract-changed-fn-names tests
;; =============================================================================

(deftest extract-changed-fn-names-test
  (testing "extracts all names from all categories"
    (let [diff {:added [{:name "a" :type :defn :line 1}]
                :removed [{:name "b" :type :defn :line 2}]
                :changed [{:name "c" :type :defn :old-line 3 :new-line 3}]}]
      (is (= #{"a" "b" "c"} (capture/extract-changed-fn-names diff)))))

  (testing "nil diff returns nil"
    (is (nil? (capture/extract-changed-fn-names nil)))))

;; =============================================================================
;; summarize-changes tests
;; =============================================================================

(deftest summarize-changes-test
  (testing "mixed changes"
    (let [diff {:added [{:name "a"} {:name "b"}]
                :removed [{:name "c"}]
                :changed [{:name "d"} {:name "e"} {:name "f"}]}]
      (is (= "+2 fns, -1 fn, ~3 modified"
             (capture/summarize-changes diff)))))

  (testing "only additions"
    (is (= "+1 fn"
           (capture/summarize-changes
            {:added [{:name "a"}] :removed [] :changed []}))))

  (testing "no structural changes"
    (is (= "no structural changes"
           (capture/summarize-changes
            {:added [] :removed [] :changed []}))))

  (testing "nil diff"
    (is (nil? (capture/summarize-changes nil)))))

;; =============================================================================
;; provenance-tags tests
;; =============================================================================

(deftest provenance-tags-test
  (testing "generates expected tags"
    (let [tags (capture/provenance-tags "src/foo/bar.clj" "foo.bar" "hive-mcp" "2026-02-15")]
      (is (some #(= "provenance" %) tags))
      (is (some #(= "ns:foo.bar" %) tags))
      (is (some #(= "file:src/foo/bar.clj" %) tags))
      (is (some #(= "project:hive-mcp" %) tags))
      (is (some #(= "date:2026-02-15" %) tags))))

  (testing "nil ns-name omits ns tag"
    (let [tags (capture/provenance-tags "src/foo.clj" nil "proj" "2026-01-01")]
      (is (not (some #(str/starts-with? % "ns:") tags))))))

;; =============================================================================
;; format-provenance-content tests
;; =============================================================================

(deftest format-provenance-content-test
  (testing "formats markdown with all sections"
    (let [diff {:added [{:name "welcome" :type :defn :line 10}]
                :removed [{:name "farewell" :type :defn :line 8}]
                :changed [{:name "greet" :type :defn :old-line 4 :new-line 4
                           :complexity-delta {:nesting-depth 0 :let-bindings 0}}]}
          content (capture/format-provenance-content "src/my/example.clj" diff "my.example" "abc1234")]
      (is (str/includes? content "## File Provenance: src/my/example.clj"))
      (is (str/includes? content "abc1234"))
      (is (str/includes? content "my.example"))
      (is (str/includes? content "`welcome`"))
      (is (str/includes? content "`farewell`"))
      (is (str/includes? content "`greet`")))))
