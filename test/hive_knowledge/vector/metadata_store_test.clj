(ns hive-knowledge.vector.metadata-store-test
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-knowledge.vector.metadata-store :as mstore]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]
            [hive-knowledge.test-support.mem-store :as ms]))

;; =============================================================================
;; Temp Directory Fixture — in-memory store for fast tests
;; =============================================================================

(defn temp-metadata-fixture [f]
  (let [id-suffix (str (System/nanoTime))]
    ;; A namespace that ran earlier may have left the process-global connection
    ;; open; set-db-path! throws outright in that case.
    (mstore/reset-for-test!)
    ;; Use in-memory config for test speed
    (mstore/set-db-path!
     (ms/mem-config
      {:store {:backend :memory
               :id (java.util.UUID/nameUUIDFromBytes
                    (.getBytes (str "metadata-test-" id-suffix)))}
       :keep-history? true}))
    (try
      (f)
      (finally
        (mstore/reset-for-test!)))))

(use-fixtures :each temp-metadata-fixture)

;; =============================================================================
;; Connection Lifecycle
;; =============================================================================

(deftest ensure-conn-returns-non-nil
  (let [conn (mstore/ensure-conn!)]
    (is (some? conn) "Connection should be non-nil after ensure-conn!")))

(deftest ensure-conn-is-idempotent
  (let [conn1 (mstore/ensure-conn!)
        conn2 (mstore/ensure-conn!)]
    (is (identical? conn1 conn2) "Repeated ensure-conn! should return same connection")))

;; =============================================================================
;; Transact and Query Roundtrip
;; =============================================================================

(deftest transact-and-pull-entry
  (mstore/transact! [{:mem-entry/id "test-1"
                      :mem-entry/type "note"
                      :mem-entry/content "Hello world"
                      :mem-entry/project-id "global"}])
  (let [result (mstore/get-entry-by-id "test-1")]
    (is (some? result))
    (is (= "test-1" (:mem-entry/id result)))
    (is (= "note" (:mem-entry/type result)))
    (is (= "Hello world" (:mem-entry/content result)))))

(deftest transact-upsert-by-identity
  (mstore/transact! [{:mem-entry/id "upsert-1"
                      :mem-entry/content "Original"}])
  (mstore/transact! [{:mem-entry/id "upsert-1"
                      :mem-entry/content "Updated"}])
  (let [result (mstore/get-entry-by-id "upsert-1")]
    (is (= "Updated" (:mem-entry/content result)))))

;; =============================================================================
;; Tags (Cardinality Many)
;; =============================================================================

(deftest tags-cardinality-many
  (mstore/transact! [{:mem-entry/id "tags-1"
                      :mem-entry/tags #{"fp" "clojure" "ddd"}}])
  (let [result (mstore/get-entry-by-id "tags-1")]
    (is (= #{"fp" "clojure" "ddd"} (set (:mem-entry/tags result))))))

;; =============================================================================
;; Domain Queries
;; =============================================================================

(deftest find-by-content-hash
  (mstore/transact! [{:mem-entry/id "hash-1"
                      :mem-entry/content-hash "abc123"}
                     {:mem-entry/id "hash-2"
                      :mem-entry/content-hash "abc123"}
                     {:mem-entry/id "hash-3"
                      :mem-entry/content-hash "def456"}])
  (let [ids (mstore/find-by-content-hash "abc123")]
    (is (= #{"hash-1" "hash-2"} (set ids)))))

(deftest find-by-type
  (mstore/transact! [{:mem-entry/id "t1" :mem-entry/type "note"}
                     {:mem-entry/id "t2" :mem-entry/type "axiom"}
                     {:mem-entry/id "t3" :mem-entry/type "note"}])
  (let [notes (mstore/find-by-type :note)]
    (is (= #{"t1" "t3"} (set notes)))))

(deftest find-by-type-with-project
  (mstore/transact! [{:mem-entry/id "p1" :mem-entry/type "note" :mem-entry/project-id "alpha"}
                     {:mem-entry/id "p2" :mem-entry/type "note" :mem-entry/project-id "beta"}
                     {:mem-entry/id "p3" :mem-entry/type "note" :mem-entry/project-id "alpha"}])
  (let [alpha-notes (mstore/find-by-type :note {:project-id "alpha"})]
    (is (= #{"p1" "p3"} (set alpha-notes)))))

(deftest find-by-tags-intersection
  (mstore/transact! [{:mem-entry/id "tg1" :mem-entry/tags #{"fp" "clojure"}}
                     {:mem-entry/id "tg2" :mem-entry/tags #{"fp" "java"}}
                     {:mem-entry/id "tg3" :mem-entry/tags #{"clojure" "ddd"}}])
  (testing "single tag"
    (let [fp (mstore/find-by-tags ["fp"])]
      (is (= #{"tg1" "tg2"} (set fp)))))
  (testing "intersection of tags"
    (let [fp-clj (mstore/find-by-tags ["fp" "clojure"])]
      (is (= #{"tg1"} (set fp-clj))))))

(deftest count-entries-all-and-by-type
  (mstore/transact! [{:mem-entry/id "c1" :mem-entry/type "note"}
                     {:mem-entry/id "c2" :mem-entry/type "axiom"}
                     {:mem-entry/id "c3" :mem-entry/type "note"}])
  (is (= 3 (mstore/count-entries)))
  (is (= 2 (mstore/count-entries :note)))
  (is (= 1 (mstore/count-entries :axiom)))
  (is (= 0 (mstore/count-entries :decision))))

(deftest all-entry-ids
  (mstore/transact! [{:mem-entry/id "a1" :mem-entry/type "note"}
                     {:mem-entry/id "a2" :mem-entry/type "axiom"}])
  (is (= #{"a1" "a2"} (set (mstore/all-entry-ids)))))

;; =============================================================================
;; Expiration
;; =============================================================================

(deftest find-expired-entries
  (let [past (str (.minusDays (java.time.ZonedDateTime/now
                               (java.time.ZoneId/systemDefault)) 1))
        future (str (.plusDays (java.time.ZonedDateTime/now
                                (java.time.ZoneId/systemDefault)) 7))]
    (mstore/transact! [{:mem-entry/id "exp-1" :mem-entry/expires past}
                       {:mem-entry/id "exp-2" :mem-entry/expires future}
                       {:mem-entry/id "exp-3"}]) ;; no expiry
    (let [expired (mstore/find-expired)]
      (is (= #{"exp-1"} (set expired))))))

(deftest find-expiring-soon-entries
  (let [soon (str (.plusDays (java.time.ZonedDateTime/now
                              (java.time.ZoneId/systemDefault)) 3))
        later (str (.plusDays (java.time.ZonedDateTime/now
                               (java.time.ZoneId/systemDefault)) 30))]
    (mstore/transact! [{:mem-entry/id "es-1" :mem-entry/expires soon}
                       {:mem-entry/id "es-2" :mem-entry/expires later}])
    (let [expiring (mstore/find-expiring-soon 7)]
      (is (= #{"es-1"} (set expiring))))))

;; =============================================================================
;; Reset
;; =============================================================================

(deftest reset-clears-data
  (testing "reset-store! reopens the same DB and keeps its data"
    (mstore/transact! [{:mem-entry/id "r1" :mem-entry/type "note"}])
    (mstore/reset-store!)
    (is (= 1 (mstore/count-entries)) "reset-store! is non-destructive"))
  (testing "delete-database! refuses without :i-mean-it"
    (is (thrown? clojure.lang.ExceptionInfo (mstore/delete-database! :yes)))
    (is (= 1 (mstore/count-entries))))
  (testing "delete-database! :i-mean-it empties the temp store"
    (mstore/delete-database! :i-mean-it)
    (is (= 0 (mstore/count-entries)) "Database should be empty after delete")))

;; =============================================================================
;; Facets over the m/=> contracts (in-memory store from the :each fixture)
;; =============================================================================

(hst/deftrifecta-from-schema datahike-schema-law
  hive-knowledge.vector.metadata-store/datahike-schema
  {:in        [:cat]
   :out       [:vector [:map [:db/ident :keyword]]]
   ;; one tx entry per declared attribute, carrying its props
   :rel       (fn [_ out] (= (set (keys mstore/mem-entry-schema)) (set (map :db/ident out))))
   :num-tests 10})

(hst/deftrifecta-from-schema find-by-type-law
  hive-knowledge.vector.metadata-store/find-by-type
  {:in        [:cat [:enum :note :axiom "note" "decision"]]
   :out       [:sequential :string]
   ;; the fixture store is empty, so every type answers no ids
   :rel       (fn [_ out] (empty? out))
   :num-tests 20})

(hst/deftrifecta-from-schema count-entries-law
  hive-knowledge.vector.metadata-store/count-entries
  {:in        [:cat [:? [:maybe [:enum :note "axiom"]]]]
   :out       [:int {:min 0}]
   :rel       (fn [_ out] (zero? out))
   :num-tests 20})

(deftest-golden domain-queries-golden
  "test/golden/vector/metadata-store-queries.edn"
  (let [past   "2000-01-01T00:00Z[UTC]"
        future "2999-01-01T00:00Z[UTC]"
        _      (mstore/transact! [{:mem-entry/id "g1" :mem-entry/type "note" :mem-entry/tags #{"fp" "kg"}
                                   :mem-entry/project-id "alpha" :mem-entry/content-hash "h1"
                                   :mem-entry/expires past}
                                  {:mem-entry/id "g2" :mem-entry/type "axiom" :mem-entry/tags #{"fp"}
                                   :mem-entry/project-id "beta" :mem-entry/content-hash "h1"
                                   :mem-entry/expires future}
                                  {:mem-entry/id "g3" :mem-entry/type "note" :mem-entry/expires "not-a-date"}])
        reads  {:by-hash        (vec (sort (mstore/find-by-content-hash "h1")))
                :by-type        (vec (sort (mstore/find-by-type :note)))
                :by-type-alpha  (vec (sort (mstore/find-by-type "note" {:project-id "alpha"})))
                :by-tags        (vec (sort (mstore/find-by-tags ["fp"])))
                :by-tags-both   (vec (sort (mstore/find-by-tags #{"fp" "kg"})))
                :by-tags-beta   (vec (sort (mstore/find-by-tags ["fp"] {:project-id "beta"})))
                :by-tags-none   (mstore/find-by-tags [])
                :expired        (vec (sort (mstore/find-expired)))
                :count-all      (mstore/count-entries)
                :count-note     (mstore/count-entries :note)
                :all-ids        (vec (sort (mstore/all-entry-ids)))
                :entry-absent   (mstore/get-entry-by-id "absent")
                :entry-g2-type  (:mem-entry/type (mstore/get-entry-by-id "g2"))}
        ;; the batch runs after every read above
        batched (mstore/run-batched
                 (fn [] (mstore/transact! [{:mem-entry/id "g4"}]) :done))]
    (assoc reads :batched batched :after-batch (mstore/count-entries))))

(deftest delete-database-refuses-without-consent-test
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"requires confirm=:i-mean-it"
                        (mstore/delete-database! :yes))))

(deftest db-handles-are-database-values-test
  (mstore/transact! [{:mem-entry/id "h"}])
  (is (ms/db? (mstore/db-snapshot)))
  (is (ms/db? (mstore/history-db)))
  (is (ms/db? (mstore/as-of-db (java.util.Date.)))))
