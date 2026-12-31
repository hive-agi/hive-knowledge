;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.synthetic-gc-test
  "Unit tests for the guarded synthetic GC + dangling-member validation.

   gc-stale-synthetics! and retract-dangling-synthetics! run against an
   in-memory stub of the synthetic GC store port (:store opt), so these tests
   never touch a real KG store."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.string :as str]
            [hive-knowledge.graph.synthetic :as s]))

(def ^:private records
  [{:kg-synthetic/id "blob"      :kg-synthetic/scope "hive" :kg-synthetic/members (vec (range 40))}
   {:kg-synthetic/id "dangling"  :kg-synthetic/scope "hive" :kg-synthetic/members ["x" "y-dead" "z"]}
   {:kg-synthetic/id "clean"     :kg-synthetic/scope "till" :kg-synthetic/members ["p" "q"]}
   {:kg-synthetic/id "orphaning" :kg-synthetic/scope "till" :kg-synthetic/members ["only-dead" "m2-dead"]}])

(def ^:private record-edges
  "[from to scope] tuples for the records above (ids are not synth- prefixed,
   so a real store would not derive them; the stub supplies them verbatim)."
  (vec (for [{:kg-synthetic/keys [id scope members]} records
             m members]
         [id m scope])))

(def ^:private orphan-edges
  "Edges of two synthetics whose node records are gone."
  [["synth-orphan-a" "e1" "hive"]
   ["synth-orphan-a" "e2" "hive"]
   ["synth-orphan-b" "e3" "till"]])

(defn- alive?
  "Fixture resolver: ids ending in -dead are gone."
  [m]
  (not (str/ends-with? (str m) "-dead")))

(defn- in-scope [scope xs scope-of]
  (if scope (filterv #(= scope (scope-of %)) xs) (vec xs)))

(defn- stub-store
  "Synthetic GC store port over fixed records + edge tuples. Mutations are
   recorded in the returned :log atom, never applied."
  [{:keys [recs edges projection-count]
    :or   {recs records edges (into record-edges orphan-edges)}}]
  (let [log (atom {:removed [] :cascaded []})]
    {:log   log
     :store {:synthetic-records (fn [scope] (in-scope scope recs :kg-synthetic/scope))
             :record-ids        (fn [] (set (map :kg-synthetic/id recs)))
             :projection-tuples (fn [scope] (in-scope scope edges #(nth % 2)))
             :projection-count  (fn [scope]
                                  (or projection-count
                                      (count (in-scope scope edges #(nth % 2)))))
             :member-live?      alive?
             :remove-synthetic! (fn [id]
                                  (swap! log update :removed conj id)
                                  {:synthetic-removed? true :edges-removed 3})
             :remove-member!    (fn [id m]
                                  (swap! log update :cascaded conj [id m])
                                  {:edges-removed 1})}}))

;; =============================================================================
;; Pure classification + report
;; =============================================================================

(deftest classify+report
  (testing "blob by size, dangling by missing member, clean excluded"
    (let [cls (into {} (map (juxt :id identity)
                            (map #(s/classify-synthetic % 15 alive?) records)))]
      (is (:blob? (cls "blob")))
      (is (:stale? (cls "blob")))
      (is (false? (:blob? (cls "dangling"))))
      (is (= 1 (:dangling-count (cls "dangling"))))
      (is (:stale? (cls "dangling")))
      (is (false? (:stale? (cls "clean"))))
      (is (false? (:orphaned-record? (cls "clean"))))))
  (testing "orphaned pseudo-record is stale without resolving members"
    (let [c (s/classify-synthetic {:kg-synthetic/id "synth-x"
                                   :kg-synthetic/members ["a-dead" "b"]
                                   ::s/orphaned-record? true}
                                  15
                                  (fn [_] (throw (ex-info "must not resolve" {}))))]
      (is (:stale? c))
      (is (:orphaned-record? c))
      (is (zero? (:dangling-count c)))))
  (testing "gc-report histogram + by-scope"
    (let [sel (filter :stale? (map #(s/classify-synthetic % 15 alive?) records))
          rep (s/gc-report sel)]
      (is (= 3 (:count rep)))
      (is (= 0 (:orphaned-records rep)))
      (is (= 1 (:blobs rep)))
      (is (= 2 (:dangling-only rep)))
      (is (= {"hive" 2 "till" 1} (:by-scope rep))))))

;; =============================================================================
;; member-resolves? fail-open contract
;; =============================================================================

(deftest member-resolves-fail-open
  (testing "resolver var ABSENT -> fail-open true (never dangling on outage)"
    (with-redefs [s/try-resolve-fn (constantly nil)]
      (is (true? (s/member-resolves? "anything")))))
  (testing "resolver returns a hit -> true"
    (with-redefs [s/try-resolve-fn (constantly (fn [_] {:found true}))]
      (is (true? (s/member-resolves? "live")))))
  (testing "resolver returns nil -> genuine dangling (false)"
    (with-redefs [s/try-resolve-fn (constantly (fn [_] nil))]
      (is (false? (s/member-resolves? "gone")))))
  (testing "resolver hangs past budget -> bounded fail-open true"
    (with-redefs [s/resolver-timeout-ms 200
                  s/try-resolve-fn (constantly (fn [_] @(promise)))]
      (is (true? (s/member-resolves? "slow"))))))

;; =============================================================================
;; synthetic-universe: edge-derived + non-vacuity
;; =============================================================================

(deftest universe-includes-synthetics-whose-record-is-gone
  (let [{:keys [store]} (stub-store {})
        u   (s/synthetic-universe store nil)
        ids (set (map :kg-synthetic/id u))]
    (is (= #{"blob" "dangling" "clean" "orphaning" "synth-orphan-a" "synth-orphan-b"} ids))
    (let [a (first (filter #(= "synth-orphan-a" (:kg-synthetic/id %)) u))]
      (is (true? (::s/orphaned-record? a)))
      (is (= ["e1" "e2"] (:kg-synthetic/members a)))
      (is (= "hive" (:kg-synthetic/scope a))))
    (is (not-any? ::s/orphaned-record? (filter #(= "clean" (:kg-synthetic/id %)) u)))))

(deftest universe-vacuous-derivation-fails-loudly
  (testing "no derived edge sources while :projects-to edges exist -> throws"
    (let [{:keys [store]} (stub-store {:recs [] :edges [] :projection-count 4432})
          ex (try (s/synthetic-universe store nil) nil
                  (catch clojure.lang.ExceptionInfo e e))]
      (is (some? ex))
      (is (= :synthetic-universe/vacuous (:reason (ex-data ex))))))
  (testing "gc and retract propagate the refusal, even in dry-run"
    (let [{:keys [store]} (stub-store {:edges [] :projection-count 1})]
      (is (thrown? clojure.lang.ExceptionInfo (s/gc-stale-synthetics! {:store store})))
      (is (thrown? clojure.lang.ExceptionInfo (s/retract-dangling-synthetics! {:store store})))))
  (testing "genuinely empty graph (no edges) is not vacuous"
    (let [{:keys [store]} (stub-store {:recs [] :edges []})]
      (is (= [] (s/synthetic-universe store nil))))))

(deftest record-in-other-scope-is-not-an-orphan
  (testing "an edge scoped differently from its record does not fake an orphan"
    (let [{:keys [store]} (stub-store {:edges [["clean" "p" "hive"]]})
          u (s/synthetic-universe store "hive")]
      (is (not-any? ::s/orphaned-record? u)))))

;; =============================================================================
;; gc-stale-synthetics! guards
;; =============================================================================

(deftest gc-dry-run-default-no-mutation
  (let [{:keys [store log]} (stub-store {})
        r (s/gc-stale-synthetics! {:store store})]
    (is (true? (:dry-run r)))
    (is (= ["blob" "dangling" "orphaning" "synth-orphan-a" "synth-orphan-b"]
           (sort (:selected-ids r))))
    (is (= 2 (get-in r [:report :orphaned-records])))
    (is (nil? (:deleted r)))
    (is (empty? (:removed @log)) "dry-run must not mutate")))

(deftest gc-i-mean-it-gating
  (testing ":dry-run false WITHOUT :i-mean-it -> blocked, no mutation"
    (let [{:keys [store log]} (stub-store {})
          r (s/gc-stale-synthetics! {:store store :dry-run false})]
      (is (true? (:dry-run r)))
      (is (empty? (:removed @log)))))
  (testing ":dry-run false + :i-mean-it true -> executes with edge cascade"
    (let [{:keys [store log]} (stub-store {})
          r (s/gc-stale-synthetics! {:store store :dry-run false :i-mean-it true})]
      (is (false? (:dry-run r)))
      (is (= 5 (get-in r [:deleted :synthetics-removed])))
      (is (= 15 (get-in r [:deleted :edges-removed])))
      (is (= #{"blob" "dangling" "orphaning" "synth-orphan-a" "synth-orphan-b"}
             (set (:removed @log)))))))

(deftest gc-scope-filter
  (let [{:keys [store]} (stub-store {})
        r (s/gc-stale-synthetics! {:store store :scope "till"})]
    (is (= ["orphaning" "synth-orphan-b"] (:selected-ids r)))))

(deftest gc-snapshot-fn-hook
  (testing "snapshot-fn fires BEFORE purge on execute, never on dry-run"
    (let [snap (atom nil)
          {:keys [store log]} (stub-store {})]
      (s/gc-stale-synthetics! {:store store :snapshot-fn #(reset! snap %)})
      (is (nil? @snap) "no snapshot on dry-run")
      (s/gc-stale-synthetics! {:store store :dry-run false :i-mean-it true
                               :snapshot-fn (fn [sel]
                                              (is (empty? (:removed @log)) "snapshot precedes purge")
                                              (reset! snap sel))})
      (is (= 5 (count @snap)) "snapshot captured the selection set"))))

;; =============================================================================
;; retract-dangling-synthetics!
;; =============================================================================

(deftest retract-dangling-guards+cascade
  (testing "dry-run default: report only, no mutation"
    (let [{:keys [store log]} (stub-store {})
          r (s/retract-dangling-synthetics! {:store store})]
      (is (true? (:dry-run r)))
      (is (= 2 (get-in r [:report :synthetics-with-dangling])))
      (is (= 2 (get-in r [:report :orphaned-records])))
      (is (= 3 (get-in r [:report :would-orphan])))
      (is (= {:removed [] :cascaded []} @log))))
  (testing "execute: >=2 live retracts members; <2 live or no record removes whole synthetic"
    (let [{:keys [store log]} (stub-store {})
          r (s/retract-dangling-synthetics! {:store store :dry-run false :i-mean-it true})]
      (is (false? (:dry-run r)))
      (is (= [["dangling" "y-dead"]] (:cascaded @log)) "member cascade for kept synthetic")
      (is (= ["orphaning" "synth-orphan-a" "synth-orphan-b"] (:removed @log))
          "whole-removal for would-orphan and record-less synthetics"))))
