;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.backends.health-test
  "Trifecta coverage for `hive-knowledge.backends.health`.

   Facets:
   - Golden: fixed clock, stubbed IHealthCheckable returning each
     BackendStatus variant -> snapshot of what `probe!` returns and
     what `status-summary` renders.
   - Property: cache TTL is honored (time < TTL -> no fresh call),
     invalidate! forces refresh, concurrent probes don't double-call.
   - Mutation: enumerate every BackendStatus variant; the mutation
     assertions in the `deftrifecta` block break (`:summary`,
     `:probe-ok?`, `:variant`, `:calls-on-miss`) invariants one at a
     time — each mutant must disagree with the golden to kill it.

   Conventions:
   - Fixed clock via `with-redefs` on `#'h/now-ms` so `:checked-at`
     values are deterministic.
   - Deterministic jitter via `:jitter-fn identity` (no +/-25% in
     tests — the jitter property itself is covered below).

   Golden root override: set `HIVE_KNOWLEDGE_TEST_ROOT` in env (or the
   `hive-knowledge.test.root` JVM property) to point somewhere other
   than the hive-knowledge project root. Normal `kaocha` runs rely on
   the default relative path; REPL-from-a-sibling-project flows use
   the override."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-dsl.adt :as adt]
            [hive-dsl.result :as r]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-knowledge.backends.health :as h]))

;; =============================================================================
;; Test fixtures — deterministic clock + stub backend
;; =============================================================================

(def ^:private fixed-clock-ms 1700000000000)

(def ^:private golden-path
  (let [root (or (System/getenv "HIVE_KNOWLEDGE_TEST_ROOT")
                 (System/getProperty "hive-knowledge.test.root"))]
    (if root
      (str root "/test/golden/backends/probe-variant.edn")
      "test/golden/backends/probe-variant.edn")))

(defrecord StubBackend [status-atom call-count]
  h/IHealthCheckable
  (health-check! [_]
    (swap! call-count inc)
    @status-atom))

(defn- stub
  "Build a stub IHealthCheckable that returns `status-result` (a
   Result-wrapped BackendStatus) every time. Tracks call count in
   the record's :call-count atom."
  [status-result]
  (->StubBackend (atom status-result) (atom 0)))

(defn- reset-cache! []
  (h/invalidate-all!))

(defn- healthy [at]
  (h/backend-status :backend/healthy {:checked-at at}))

(defn- degraded [at reason msg]
  (h/backend-status :backend/degraded
                    {:checked-at at :reason reason :message msg}))

(defn- down [at reason since]
  (h/backend-status :backend/down
                    {:checked-at at :reason reason :since since}))

;; =============================================================================
;; Golden — one entry per BackendStatus variant (via probe! + summary)
;; =============================================================================
;;
;; `probe-and-summarise` is pure-given-clock thanks to with-redefs:
;; each case runs in isolation with a FRESH cache so the golden
;; captures the exact status returned for that stubbed IHealthCheckable.

(defn probe-and-summarise
  "Test helper: reset cache, probe a stub returning `status`, return
   a map with :probe-ok?, :status, :summary, :variant, :calls-on-miss.
   `:jitter-fn` is identity so expiry is fully deterministic."
  [status]
  (reset-cache!)
  (with-redefs [h/now-ms (fn [] fixed-clock-ms)]
    (let [backend (stub (r/ok status))
          result  (h/probe! backend :stub {:jitter-fn identity
                                           :ttl-ms    30000})]
      {:probe-ok?     (r/ok? result)
       :status        (:ok result)
       :summary       (h/status-summary (:ok result))
       :variant       (adt/adt-variant (:ok result))
       :calls-on-miss @(:call-count backend)})))

(def ^:private variant-cases
  {:healthy  (healthy  fixed-clock-ms)
   :degraded (degraded fixed-clock-ms :milvus/slow  "rpc > 500ms")
   :down     (down     fixed-clock-ms :milvus/dead  fixed-clock-ms)})

(deftrifecta probe-variant-contract
  hive-knowledge.backends.health-test/probe-and-summarise
  {:golden-path golden-path
   :cases       variant-cases
   :mutations
   [["drop-summary"
     (fn [status]
       (-> (probe-and-summarise status)
           (assoc :summary "")))]
    ["lose-ok"
     (fn [status]
       (-> (probe-and-summarise status)
           (assoc :probe-ok? false)))]
    ["wrong-variant"
     (fn [status]
       (-> (probe-and-summarise status)
           (assoc :variant :backend/unknown)))]
    ["double-call"
     (fn [status]
       (-> (probe-and-summarise status)
           (assoc :calls-on-miss 2)))]]})

;; =============================================================================
;; Property — cache TTL honored, invalidate forces refresh, single-flight
;; =============================================================================

(def ^:private gen-status
  (gen/elements
    [(healthy  fixed-clock-ms)
     (degraded fixed-clock-ms :milvus/slow "slow")
     (down     fixed-clock-ms :milvus/dead fixed-clock-ms)]))

(tc/defspec ttl-honored 100
  (prop/for-all [status gen-status
                 delta  (gen/choose 0 29999)]  ;; strictly inside 30s TTL
    (reset-cache!)
    (let [backend (stub (r/ok status))]
      (with-redefs [h/now-ms (fn [] fixed-clock-ms)]
        (h/probe! backend :ttl-stub
                  {:ttl-ms 30000 :jitter-fn identity}))
      (with-redefs [h/now-ms (fn [] (+ fixed-clock-ms delta))]
        (h/probe! backend :ttl-stub
                  {:ttl-ms 30000 :jitter-fn identity}))
      (= 1 @(:call-count backend)))))

(tc/defspec invalidate-forces-refresh 50
  (prop/for-all [status gen-status]
    (reset-cache!)
    (with-redefs [h/now-ms (fn [] fixed-clock-ms)]
      (let [backend (stub (r/ok status))]
        (h/probe! backend :inv-stub
                  {:ttl-ms 30000 :jitter-fn identity})
        (h/invalidate! :inv-stub)
        (h/probe! backend :inv-stub
                  {:ttl-ms 30000 :jitter-fn identity})
        (= 2 @(:call-count backend))))))

(tc/defspec ttl-expiry-triggers-refresh 50
  (prop/for-all [status gen-status
                 over   (gen/choose 1 5000)]
    (reset-cache!)
    (let [backend (stub (r/ok status))]
      (with-redefs [h/now-ms (fn [] fixed-clock-ms)]
        (h/probe! backend :exp-stub
                  {:ttl-ms 30000 :jitter-fn identity}))
      (with-redefs [h/now-ms (fn [] (+ fixed-clock-ms 30000 over))]
        (h/probe! backend :exp-stub
                  {:ttl-ms 30000 :jitter-fn identity}))
      (= 2 @(:call-count backend)))))

(deftest concurrent-probes-single-flight
  (testing "N threads racing on a cold cache -> exactly one health-check! call"
    (reset-cache!)
    (with-redefs [h/now-ms (fn [] fixed-clock-ms)]
      (let [counter (atom 0)
            slow    (reify h/IHealthCheckable
                      (health-check! [_]
                        (swap! counter inc)
                        (Thread/sleep 50)
                        (r/ok (healthy fixed-clock-ms))))
            threads 20
            latch   (promise)
            results (atom [])
            futures (doall
                      (for [_ (range threads)]
                        (future
                          @latch
                          (let [rr (h/probe! slow :race
                                             {:ttl-ms    30000
                                              :jitter-fn identity})]
                            (swap! results conj rr)))))]
        (deliver latch :go)
        (doseq [f futures] @f)
        (is (= 1 @counter)
            "single-flight: only one caller invokes health-check!")
        (is (= threads (count @results))
            "all racers received a result")
        (is (every? r/ok? @results)
            "all results are :ok")))))

;; =============================================================================
;; Variant exhaustiveness — adt-case in status-summary
;; =============================================================================
;;
;; If someone adds a BackendStatus variant without updating
;; status-summary, `adt-case` throws at compile time; if someone
;; renames a variant, the golden catches it. These deftests document
;; the expected variant set explicitly so the intent is spelled out
;; next to the assertions.

(def expected-variants
  #{:backend/healthy :backend/degraded :backend/down})

(deftest variant-set-locked
  (is (= expected-variants
         (adt/type-variants :BackendStatus))
      "BackendStatus variant set is locked — adding/removing a variant
       requires updating this test and all adt-case call sites."))

(deftest status-summary-exhaustive
  (testing "every variant produces a non-empty string"
    (doseq [[label status] variant-cases]
      (let [s (h/status-summary status)]
        (is (string? s) (str label " summary not a string"))
        (is (pos? (count s)) (str label " summary was empty"))))))

;; =============================================================================
;; Adapter — milvus-adapter over injected cache (hive-milvus not on
;; classpath in test; we inject the resolver directly)
;; =============================================================================

(deftest milvus-adapter-healthy
  (testing "alive? true -> :backend/healthy with cache ts as :checked-at"
    (let [adapter (h/milvus-adapter nil
                    {:resolve-cache-fn (fn [] {:ts 111 :alive? true})
                     :clock-fn         (fn [] 222)})
          result  (h/health-check! adapter)]
      (is (r/ok? result))
      (is (= :backend/healthy (adt/adt-variant (:ok result))))
      (is (= 111 (:checked-at (:ok result)))))))

(deftest milvus-adapter-down
  (testing "alive? false -> :backend/down with cache ts as :since"
    (let [adapter (h/milvus-adapter nil
                    {:resolve-cache-fn (fn [] {:ts 999 :alive? false})
                     :clock-fn         (fn [] 1000)})
          result  (h/health-check! adapter)]
      (is (r/ok? result))
      (is (= :backend/down (adt/adt-variant (:ok result))))
      (is (= 999 (:since (:ok result))))
      (is (= :milvus/cache-reports-dead (:reason (:ok result)))))))

(deftest milvus-adapter-no-cache
  (testing "resolver returns nil -> err (machinery failure, not a status)"
    (let [adapter (h/milvus-adapter nil
                    {:resolve-cache-fn (fn [] nil)
                     :clock-fn         (fn [] 42)})
          result  (h/health-check! adapter)]
      (is (r/err? result))
      (is (= :backend/check-failed (:error result))))))

;; =============================================================================
;; Force flag — bypasses cache even when fresh
;; =============================================================================

(deftest force-refresh-bypasses-cache
  (reset-cache!)
  (with-redefs [h/now-ms (fn [] fixed-clock-ms)]
    (let [backend (stub (r/ok (healthy fixed-clock-ms)))]
      (h/probe! backend :force-stub
                {:ttl-ms 30000 :jitter-fn identity})
      (h/probe! backend :force-stub
                {:ttl-ms 30000 :jitter-fn identity :force? true})
      (is (= 2 @(:call-count backend))
          "force? true triggers a fresh health-check! despite warm cache"))))

;; =============================================================================
;; Jitter — property: jittered TTL is within +/-25% of base
;; =============================================================================

(tc/defspec jitter-within-bounds 200
  (prop/for-all [base (gen/choose 1000 60000)]
    (let [j (h/jittered-ttl-ms base)]
      (and (<= (long (* base 0.75)) j)
           (<= j (long (* base 1.25)))))))
