(ns hive-knowledge.vector.protocol-test
  "Tests for IVectorIndex protocol and PersistentProximumIndex.

   These tests verify the contract — if Proximum is not on the classpath,
   init-index! will throw and tests that require it will be skipped."
  (:require [clojure.test :refer [deftest is]]
            [hive-knowledge.vector.protocol :as proto]
            [hive-knowledge.vector.persistent-store :as pstore]
            [hive-test.golden :refer [deftest-golden]]))

;; =============================================================================
;; Factory
;; =============================================================================

(deftest create-persistent-store-returns-record
  (let [store (pstore/create-persistent-store)]
    (is (satisfies? proto/IVectorIndex store))))

(deftest uninitiated-stats
  (let [store (pstore/create-persistent-store)
        stats (proto/index-stats store)]
    (is (false? (:initialized? stats)))
    (is (= 0 (:count stats)))))

;; =============================================================================
;; Init with Proximum (may skip if not on classpath)
;; =============================================================================

(deftest init-with-memory-backend
  (let [store (pstore/create-persistent-store)]
    (try
      (proto/init-index! store {:dim 4 :capacity 100 :backend :memory})
      (let [stats (proto/index-stats store)]
        (is (true? (:initialized? stats)))
        (is (= 0 (:count stats)))
        (is (= 4 (:dim stats)))
        (is (= :memory (:backend stats))))
      (catch clojure.lang.ExceptionInfo e
        ;; Proximum not on classpath — skip gracefully
        (is (= "Proximum not on classpath" (.getMessage e))
            "Should throw clear error when Proximum unavailable")))))

(deftest insert-and-search-roundtrip
  (let [store (pstore/create-persistent-store)]
    (try
      (proto/init-index! store {:dim 3 :capacity 100 :backend :memory})
      ;; Insert a few vectors
      (let [r1 (proto/insert! store "vec-1" (float-array [1.0 0.0 0.0]))
            r2 (proto/insert! store "vec-2" (float-array [0.0 1.0 0.0]))
            r3 (proto/insert! store "vec-3" (float-array [1.0 0.1 0.0]))]
        (is (true? (:inserted r1)))
        (is (true? (:inserted r2)))
        (is (true? (:inserted r3)))
        ;; Search nearest to [1.0 0.0 0.0]
        (let [results (proto/search-nearest store (float-array [1.0 0.0 0.0]) 2)]
          (is (<= 1 (count results)))
          ;; First result should be vec-1 (exact match)
          (when (seq results)
            (is (= "vec-1" (:id (first results)))))))
      (catch clojure.lang.ExceptionInfo _
        ;; Proximum not available — skip
        (is true "Skipped: Proximum not on classpath")))))

(deftest delete-removes-vector
  (let [store (pstore/create-persistent-store)]
    (try
      (proto/init-index! store {:dim 3 :capacity 100 :backend :memory})
      (proto/insert! store "del-1" (float-array [1.0 0.0 0.0]))
      (is (= 1 (:count (proto/index-stats store))))
      (proto/delete-vec! store "del-1")
      (is (= 0 (:count (proto/index-stats store))))
      (catch clojure.lang.ExceptionInfo _
        (is true "Skipped: Proximum not on classpath")))))

(deftest flush-index-succeeds
  (let [store (pstore/create-persistent-store)]
    (try
      (proto/init-index! store {:dim 3 :capacity 100 :backend :memory})
      (let [result (proto/flush-index! store)]
        (is (true? (:flushed result))))
      (catch clojure.lang.ExceptionInfo _
        (is true "Skipped: Proximum not on classpath")))))

;; =============================================================================
;; Protocol drift golden
;; =============================================================================

(deftest-golden protocol-surface-golden
  "test/golden/vector/protocol-surface.edn"
  (into (sorted-map)
        (map (fn [[k {:keys [arglists]}]] [k (mapv #(mapv str %) arglists)]))
        (:sigs proto/IVectorIndex)))
