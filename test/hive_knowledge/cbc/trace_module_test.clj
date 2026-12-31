(ns hive-knowledge.cbc.trace-module-test
  "The current spec hash is a fact of each module: a new hash for one module
   makes that module's stamps stale and leaves every other module alone."
  (:require [clojure.test :refer [deftest is testing]]
            [datascript.core :as d]
            [hive-domain.core :as domain]
            [hive-domain.evidence :as evidence]
            [hive-knowledge.cbc.outbound-example :as outbound]
            [hive-knowledge.cbc.tank-example :as tank]
            [hive-knowledge.cbc.trace :as trace]
            [hive-knowledge.cbc.trace-test :as tt]))

(def ^:private outbound-facts
  (trace/facts-of tt/artifact tt/bundle tt/requirements))

(def ^:private tank-facts
  (trace/facts-of tank/artifact (tank/bundle-of tank/ok-run) tank/requirements))

(deftest the-current-hash-is-a-fact-per-module
  (let [db (trace/db-of outbound-facts tank-facts)]
    (testing "each module has its own current hash"
      (is (= {:outbound/v1 tt/current :tank/v1 (evidence/spec-hash tank/spec)}
             (trace/current-hashes db))))
    (testing "both modules answer in one db"
      (is (= #{:outbound/capacity :outbound/fenced-start :tank/bounded :tank/drains}
             (trace/established db)))
      (is (= #{} (trace/stale db))))
    (testing "a new hash of one module, asserted alone, stales only that module"
      (let [moved (d/db-with db [{:current/module :tank/v1 :current/hash tt/old-hash}])]
        (is (= #{:outbound/capacity :outbound/fenced-start} (trace/established moved)))
        (is (= :stale (get (trace/law-levels moved) :tank/bounded)))
        (is (contains? (trace/unsatisfied moved) :req/no-overflow))
        (is (not (contains? (trace/unsatisfied moved) :req/fenced)))))
    (testing "a module with no current hash has no current stamp"
      (let [unknown (trace/db-of (remove :current/module tank-facts))]
        (is (= #{} (trace/established unknown)))
        (is (= :stale (get (trace/law-levels unknown) :tank/bounded)))))))

(deftest two-modules-may-not-declare-one-law
  (testing "a merge would keep one module's requirement and judge both by it"
    (let [twin (trace/facts-of (domain/compile-domain outbound/defective-spec) nil {})
          thrown (try (trace/db-of outbound-facts twin) nil
                      (catch clojure.lang.ExceptionInfo e (ex-data e)))]
      (is (= :hive-knowledge.cbc.trace/shared-ids (:error thrown)))
      (is (= #{:outbound/v1 :outbound/unfenced-v1}
             (get-in thrown [:ids :outbound/capacity])))))
  (testing "control: one module's facts of two hashes merge"
    (is (some? (trace/db-of outbound-facts
                            (trace/facts-of tt/artifact (assoc tt/bundle :spec-hash tt/old-hash)
                                            tt/requirements))))))
