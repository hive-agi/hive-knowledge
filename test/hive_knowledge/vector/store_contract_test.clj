;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.vector.store-contract-test
  "Contract test skeleton for IVectorStore.

   All tests are tagged ^:contract so a runner can invoke them by binding
   *store-factory* to any IVectorStore implementation constructor.

   Usage from a backend runner (e.g. hive-qdrant):
     (binding [sct/*store-factory* #(my-backend/create {:dim 3})]
       (clojure.test/run-tests 'hive-knowledge.vector.store-contract-test))

   See decision memory 20260414103534-4b0c9384 section 6."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-knowledge.vector.store :as ivs]
            [hive-dsl.result :as r]))

;; =============================================================================
;; Factory binding -- backends plug in here
;; =============================================================================

(def ^:dynamic *store-factory*
  "Zero-arg fn returning a fresh IVectorStore instance.
   Must be bound before running these tests."
  nil)

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- make-store
  "Create a store from the bound factory, or skip if unbound."
  []
  (when-not *store-factory*
    (throw (ex-info "No *store-factory* bound — cannot run contract tests"
                    {:hint "Bind *store-factory* to a zero-arg fn returning IVectorStore"})))
  (*store-factory*))

(defn- run-only-with-factory
  "Run the suite when a backend runner bound *store-factory*; skip it in a
   plain whole-repo run, where hive-knowledge has no IVectorStore of its own."
  [f]
  (when *store-factory* (f)))

(use-fixtures :once run-only-with-factory)

(def ^:private sample-entry
  {:id      "contract-test-1"
   :vector  (float-array [1.0 0.0 0.0])
   :payload {:tags #{"test" "contract"} :source "contract-test"}})

(def ^:private sample-entry-2
  {:id      "contract-test-2"
   :vector  (float-array [0.0 1.0 0.0])
   :payload {:tags #{"test" "other"} :source "contract-test"}})

(def ^:private sample-entry-3
  {:id      "contract-test-3"
   :vector  (float-array [0.0 0.0 1.0])
   :payload {:tags #{"contract" "third"} :source "contract-test"}})

;; =============================================================================
;; Contract tests — tagged ^:contract
;; =============================================================================

(deftest ^:contract add-and-get-roundtrip-test
  (testing "add! then get-by-id returns the same entry"
    (let [store      (make-store)
          add-result (ivs/add! store sample-entry)]
      (is (r/ok? add-result) "add! should return ok")
      (let [get-result (ivs/get-by-id store "contract-test-1")]
        (is (r/ok? get-result) "get-by-id should return ok for existing entry")
        (when (r/ok? get-result)
          (let [retrieved (:ok get-result)]
            (is (= "contract-test-1" (:id retrieved)))
            (is (some? (:payload retrieved)))))))))

(deftest ^:contract update-roundtrip-test
  (testing "add! then update! modifies the entry"
    (let [store (make-store)
          _     (ivs/add! store sample-entry)
          upd   (ivs/update! store "contract-test-1"
                             {:payload {:tags #{"updated"} :source "contract-test"}})]
      (is (r/ok? upd) "update! should return ok")
      (let [get-result (ivs/get-by-id store "contract-test-1")]
        (is (r/ok? get-result))
        (when (r/ok? get-result)
          (is (contains? (get-in (:ok get-result) [:payload :tags]) "updated")))))))

(deftest ^:contract delete-roundtrip-test
  (testing "add! then delete! makes entry unretrievable"
    (let [store (make-store)
          _     (ivs/add! store sample-entry)
          del   (ivs/delete! store "contract-test-1")]
      (is (r/ok? del) "delete! should return ok")
      (let [get-result (ivs/get-by-id store "contract-test-1")]
        (is (r/err? get-result) "get-by-id after delete should return err")))))

(deftest ^:contract search-returns-similar-test
  (testing "search returns entries ordered by vector similarity"
    (let [store (make-store)]
      (ivs/add! store sample-entry)
      (ivs/add! store sample-entry-2)
      (ivs/add! store sample-entry-3)
      (let [result (ivs/search store (float-array [1.0 0.1 0.0]) {:k 2})]
        (is (r/ok? result) "search should return ok")
        (when (r/ok? result)
          (let [hits (:ok result)]
            (is (sequential? hits))
            (is (<= 1 (count hits)))
            ;; Nearest to [1.0 0.1 0.0] should be contract-test-1 [1.0 0.0 0.0]
            (is (= "contract-test-1" (:id (first hits))))))))))

(deftest ^:contract query-by-tags-filters-test
  (testing "query-by-tags returns only entries matching tag filter"
    (let [store (make-store)]
      (ivs/add! store sample-entry)
      (ivs/add! store sample-entry-2)
      (ivs/add! store sample-entry-3)
      (let [result (ivs/query-by-tags store #{"contract"} {:match-mode :all})]
        (is (r/ok? result) "query-by-tags should return ok")
        (when (r/ok? result)
          (let [hits (:ok result)]
            (is (sequential? hits))
            ;; sample-entry and sample-entry-3 have "contract" tag
            (is (every? #(contains? (get-in % [:payload :tags]) "contract") hits))))))))

(deftest ^:contract err-on-missing-id-test
  (testing "get-by-id for nonexistent ID returns err"
    (let [store  (make-store)
          result (ivs/get-by-id store "nonexistent-id-12345")]
      (is (r/err? result) "get-by-id for missing ID should return err"))))

(deftest ^:contract err-on-delete-missing-test
  (testing "delete! for nonexistent ID returns err or ok-with-noop"
    (let [store  (make-store)
          result (ivs/delete! store "nonexistent-id-12345")]
      ;; Backends may return ok {:deleted false} or err — both are valid
      (is (some? result) "delete! should return a result"))))

;; =============================================================================
;; Protocol shape assertion
;; =============================================================================

(deftest ^:contract protocol-satisfies-test
  (testing "factory produces an IVectorStore-satisfying object"
    (let [store (make-store)]
      (is (satisfies? ivs/IVectorStore store)
          "Store must satisfy IVectorStore protocol"))))

(deftest ^:contract sentinel-version-test
  (testing "IVectorStore sentinel is v1"
    (is (= :hive-knowledge.vector.store/v1 ivs/IVectorStore-sentinel)
        "Protocol sentinel must be ::v1")))
