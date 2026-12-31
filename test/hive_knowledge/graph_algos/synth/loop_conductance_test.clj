;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.synth.loop-conductance-test
  "Orchestration contract for ConductanceLoop (ISynthLoop) — the EFFECT stratum
   sitting over the pure conductance scorer (synthetic-quality-trifecta-test).

   The loop's job is COORDINATION, not math: resolve synthetics, keep only the
   unscored ones (missing-only, unless :rescore-all?), delegate scoring to
   quality/backfill!, assemble the run summary, and surface KG-unavailability as
   an error. So every test here stubs the two collaborators at their seams —
   quality/backfill! (DIP: the effectful scorer) and the IKgReader — and the
   loop runs with ZERO IO. It never opens or writes a datahike store, which is
   mandatory: backfill! resolves a live hive-mcp transact! whenever hive-mcp is
   on the classpath (it is, even under -M:test), so an un-stubbed run would
   pollute the real KG."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.graph-algos.synth.loop-conductance :as lc]
            [hive-knowledge.graph.synthetic-quality :as q]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-knowledge.graph-algos.protocols :as p]
            [hive-dsl.result :as r]
            [hive-test.golden :refer [deftest-golden]]))

(def ^:private weights (adapters/make-default-weights))

;; -- seams --------------------------------------------------------------------

(defn- edge [from to] {:from from :to to :relation :refines :confidence 1.0})

(defn- fake-reader
  "IKgReader stub — edge content is irrelevant because backfill! is stubbed."
  [edges]
  (reify p/IKgReader
    (-nodes [_ _snapshot] [])
    (-edges [_ _snapshot] edges)
    (-node-ids-by-tag [_ _snapshot _tag] [])
    (-neighbors [_ _snapshot _id _direction] [])))

(defn- make-loop []
  (lc/->ConductanceLoop (fake-reader [(edge "a" "b")]) weights))

(defn- synth
  "Synthetic node; a stored :kg-synthetic/conductance marks it already-scored."
  ([id]     {:kg-synthetic/id id :kg-synthetic/members #{id "m"}})
  ([id phi] (assoc (synth id) :kg-synthetic/conductance phi)))

(defn- spy-backfill
  "Stub for quality/backfill! that records the ids it was asked to score and
   returns a canned success (no persistence)."
  [captured]
  (fn [_edges _weight-fn targets]
    (reset! captured (mapv :kg-synthetic/id targets))
    (r/ok {:scored (count targets) :persisted 0 :skipped 0})))

;; -- missing-only vs rescore-all ----------------------------------------------

(deftest missing-only-delegates-only-unscored-targets
  (testing "synthetics with a stored conductance are skipped, not re-scored"
    (let [captured (atom nil)]
      (with-redefs [lc/resolve-synthetics (fn [] [(synth "S1") (synth "S2" 0.9) (synth "S3")])
                    q/backfill!            (spy-backfill captured)]
        (let [res (p/-run (make-loop) ::live {})]
          (is (not (r/err? res)))
          (is (= ["S1" "S3"] (sort @captured)))     ;; S2 already scored → filtered out
          (is (= :conductance (:loop (:ok res))))
          (is (= 2 (:scored (:ok res))))
          (is (= 1 (:skipped (:ok res)))))))))       ;; the one already-scored synthetic

(deftest rescore-all-bypasses-the-missing-filter
  (testing ":rescore-all? scores every synthetic regardless of stored value"
    (let [captured (atom nil)]
      (with-redefs [lc/resolve-synthetics (fn [] [(synth "S1") (synth "S2" 0.9)])
                    q/backfill!            (spy-backfill captured)]
        (let [res (p/-run (make-loop) ::live {:rescore-all? true})]
          (is (= ["S1" "S2"] (sort @captured)))
          (is (= 2 (:scored (:ok res))))
          (is (= 0 (:skipped (:ok res)))))))))

;; -- degenerate + error paths -------------------------------------------------

(deftest all-scored-is-a-noop-that-never-calls-backfill
  (testing "when nothing is unscored the loop short-circuits without scoring"
    (let [called (atom false)]
      (with-redefs [lc/resolve-synthetics (fn [] [(synth "S1" 0.1) (synth "S2" 0.2)])
                    q/backfill!            (fn [& _] (reset! called true) (r/ok {}))]
        (let [res (p/-run (make-loop) ::live {})]
          (is (false? @called))
          (is (= 0 (:scored (:ok res))))
          (is (= 2 (:skipped (:ok res)))))))))

(deftest kg-unavailable-surfaces-as-error
  (testing "a nil synthetics resolution is a hard error, not an empty success"
    (with-redefs [lc/resolve-synthetics (fn [] nil)
                  q/backfill!            (fn [& _] (throw (AssertionError. "backfill! must not run")))]
      (let [res (p/-run (make-loop) ::live {})]
        (is (r/err? res))
        (is (= :conductance/synthetics-unavailable (:error res)))))))

(deftest backfill-error-propagates-unwrapped
  (testing "a scoring failure surfaces verbatim (railway short-circuit)"
    (with-redefs [lc/resolve-synthetics (fn [] [(synth "S1")])
                  q/backfill!            (fn [& _] (r/err :synthetic-quality/backfill-failed))]
      (let [res (p/-run (make-loop) ::live {})]
        (is (r/err? res))
        (is (= :synthetic-quality/backfill-failed (:error res)))))))

(deftest last-run-store-reflects-latest-summary
  (testing "the loop publishes its last summary for status/scheduler readback"
    (with-redefs [lc/resolve-synthetics (fn [] [(synth "S1")])
                  q/backfill!            (spy-backfill (atom nil))]
      (p/-run (make-loop) ::live {})
      (is (= :conductance (:loop (lc/last-run))))
      (is (= 1 (:scored (lc/last-run)))))))

;; The loop resolves its synthetics through requiring-resolve with no injected
;; port, so a run cannot be faceted without a redefinition. The golden pins
;; what is reachable through its public surface alone.
(deftest-golden conductance-surface-golden
  "test/golden/graph_algos/synth/loop-conductance.edn"
  {:name          (p/-loop-name (lc/make-loop))
   :name-with-opt (p/-loop-name (lc/make-loop {:cuts #{:co-accessed}}))
   :nil-opts      (p/-loop-name (lc/make-loop nil))
   :loop-type     (.getSimpleName (class (lc/make-loop)))})
