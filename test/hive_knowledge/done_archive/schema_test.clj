(ns hive-knowledge.done-archive.schema-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.done-archive.schema :as schema]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

;; =============================================================================
;; Schema Completeness
;; =============================================================================

(deftest full-schema-returns-all-three-entity-types
  (let [s (schema/full-schema)]
    (testing "done-task attributes present"
      (is (contains? s :done-task/id))
      (is (contains? s :done-task/title))
      (is (contains? s :done-task/scope))
      (is (contains? s :done-task/agent-id))
      (is (contains? s :done-task/completed-at))
      (is (contains? s :done-task/archived-at))
      (is (contains? s :done-task/files))
      (is (contains? s :done-task/tags))
      (is (contains? s :done-task/session-id))
      (is (contains? s :done-task/duration-ms))
      (is (contains? s :done-task/context)))
    (testing "task-edge attributes present"
      (is (contains? s :task-edge/id))
      (is (contains? s :task-edge/from))
      (is (contains? s :task-edge/to))
      (is (contains? s :task-edge/relation))
      (is (contains? s :task-edge/created-at))
      (is (contains? s :task-edge/created-by))
      (is (contains? s :task-edge/confidence)))
    (testing "milestone attributes present"
      (is (contains? s :milestone/id))
      (is (contains? s :milestone/name))
      (is (contains? s :milestone/scope))
      (is (contains? s :milestone/description))
      (is (contains? s :milestone/target-date))
      (is (contains? s :milestone/created-at))
      (is (contains? s :milestone/status))
      (is (contains? s :milestone/task-ids)))))

(deftest full-schema-has-correct-cardinality-many
  (let [s (schema/full-schema)]
    (testing "cardinality/many fields"
      (is (= :db.cardinality/many (get-in s [:done-task/files :db/cardinality])))
      (is (= :db.cardinality/many (get-in s [:done-task/tags :db/cardinality])))
      (is (= :db.cardinality/many (get-in s [:milestone/task-ids :db/cardinality]))))))

(deftest full-schema-has-unique-identity-keys
  (let [s (schema/full-schema)]
    (testing "unique identity attributes"
      (is (= :db.unique/identity (get-in s [:done-task/id :db/unique])))
      (is (= :db.unique/identity (get-in s [:task-edge/id :db/unique])))
      (is (= :db.unique/identity (get-in s [:milestone/id :db/unique]))))))

;; =============================================================================
;; Datahike Schema (passthrough)
;; =============================================================================

(deftest datahike-schema-is-the-full-schema-passthrough
  (is (seq (schema/datahike-schema)))
  (is (contains? (schema/datahike-schema) :done-task/id))
  (is (= (schema/full-schema) (schema/datahike-schema))
      "Datahike takes the DataScript-style schema unchanged"))

(deftest translate-schema-preserves-cardinality
  (let [translated (schema/datahike-schema)]
    (testing "cardinality preserved after translation"
      (is (= :db.cardinality/many (get-in translated [:done-task/files :db/cardinality])))
      (is (= :db.cardinality/many (get-in translated [:done-task/tags :db/cardinality])))
      (is (= :db.cardinality/many (get-in translated [:milestone/task-ids :db/cardinality]))))))

;; =============================================================================
;; Validation Functions
;; =============================================================================

(deftest valid-task-edge-relation-accepts-known-relations
  (doseq [rel [:depends-on :derived-from :supersedes :refines]]
    (is (true? (schema/valid-task-edge-relation? rel))
        (str "Should accept " rel))))

(deftest valid-task-edge-relation-rejects-unknown
  (doseq [rel [:random-rel :co-accessed :implements nil]]
    (is (not (schema/valid-task-edge-relation? rel))
        (str "Should reject " rel))))

(deftest valid-milestone-status-accepts-known
  (doseq [status [:open :completed :abandoned]]
    (is (true? (schema/valid-milestone-status? status))
        (str "Should accept " status))))

(deftest valid-milestone-status-rejects-unknown
  (doseq [status [:active :done :closed nil]]
    (is (not (schema/valid-milestone-status? status))
        (str "Should reject " status))))

(deftest valid-confidence-range
  (testing "accepts valid range"
    (is (true? (schema/valid-confidence? 0.0)))
    (is (true? (schema/valid-confidence? 0.5)))
    (is (true? (schema/valid-confidence? 1.0))))
  (testing "rejects out of range"
    (is (not (schema/valid-confidence? -0.1)))
    (is (not (schema/valid-confidence? 1.1)))
    (is (not (schema/valid-confidence? nil)))))

;; =============================================================================
;; Facets over the m/=> contracts
;; =============================================================================

(hst/deftrifecta-from-schema valid-task-edge-relation?-law
  hive-knowledge.done-archive.schema/valid-task-edge-relation?
  {:in        [:cat [:or [:enum :depends-on :derived-from :supersedes :refines]
                     [:enum :co-accessed :implements :relates] :string :nil]]
   :out       :boolean
   :rel       (fn [[x] out] (= out (contains? #{:depends-on :derived-from :supersedes :refines} x)))
   :num-tests 200})

(hst/deftrifecta-from-schema valid-milestone-status?-law
  hive-knowledge.done-archive.schema/valid-milestone-status?
  {:in        [:cat [:or [:enum :open :completed :abandoned] [:enum :active :done :closed] :string :nil]]
   :out       :boolean
   :rel       (fn [[x] out] (= out (contains? #{:open :completed :abandoned} x)))
   :num-tests 200})

(hst/deftrifecta-from-schema valid-confidence?-law
  hive-knowledge.done-archive.schema/valid-confidence?
  {:in        [:cat [:or [:double {:min -2.0 :max 2.0}] [:int {:min -2 :max 2}] :string :nil]]
   :out       :boolean
   ;; true exactly for numbers in the closed unit interval
   :rel       (fn [[x] out] (= out (boolean (and (number? x) (<= 0 x 1)))))
   :num-tests 200})

(deftest-golden schema-attributes-golden
  "test/golden/done_archive/schema-attributes.edn"
  (into (sorted-map)
        (map (fn [[k v]] [k (into (sorted-map) (dissoc v :db/doc))]))
        (schema/datahike-schema)))

;; (Removed) :value-type-map coverage test — Datalevin-only concept;
;; Datahike uses the schema map directly, so the translation table no
;; longer exists. The `datahike-schema` round-trip test above already
;; covers per-attr value-type assertions.
