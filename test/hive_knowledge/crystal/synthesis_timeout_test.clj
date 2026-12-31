(ns hive-knowledge.crystal.synthesis-timeout-test
  "Regression tests for the wall-clock bound on LLM synthesis calls.

   `timed-llm-call` previously ignored its `timeout-ms` argument, so
   `synthesis-timeout-ms` was inert and a slow or hung provider had no
   bound at all. Callers depend on a nil return to fall back to the
   mechanical summary, so an unbounded call meant the fallback never fired.

   Covered:
     T1 in-budget call returns its value
     T2 overrunning call returns nil
     T3 overrunning call returns near the budget, not the call duration
     T4 a nil-returning call still yields nil (fallback path preserved)"
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.crystal.synthesis :as synth]
            [hive-knowledge.catchup.resolve :as resolve]))

(def ^:private timed-llm-attempt
  "Private var under test."
  #'synth/timed-llm-attempt)

(def ^:private llm-call-var
  "Private collaborator stubbed per test."
  #'synth/llm-call-result)

;; =============================================================================
;; T1 — In-budget call returns its value
;; =============================================================================

(deftest in-budget-call-returns-content
  (testing "A call completing inside the budget returns its content"
    (with-redefs-fn {llm-call-var (fn [_ _]
                                    {:status :ok
                                     :content "synthesised"})}
      (fn []
        (is (= {:status :ok
                :content "synthesised"}
               (timed-llm-attempt ::backend [] 5000)))))))

;; =============================================================================
;; T2/T3 — Overrunning call is bounded and yields nil
;; =============================================================================

(deftest overrunning-call-returns-failure-near-the-budget
  (testing "A call exceeding the budget returns a timeout failure"
    (with-redefs-fn {llm-call-var (fn [_ _]
                                    (try
                                      (Thread/sleep 10000)
                                      {:status :ok
                                       :content "too-late"}
                                      (catch InterruptedException _
                                        {:status :failed
                                         :reason :interrupted})))}
      (fn []
        (let [t0      (System/currentTimeMillis)
              result  (timed-llm-attempt ::backend [] 300)
              elapsed (- (System/currentTimeMillis) t0)]
          (is (= {:status :failed
                  :reason :timeout}
                 result))
          (is (< elapsed 3000)
              (str "Must return near the 300ms budget, not the 10s call "
                   "(observed " elapsed "ms)")))))))

;; =============================================================================
;; T4 — nil from the provider is still nil (fallback path preserved)
;; =============================================================================

(deftest empty-returning-call-yields-failure
  (testing "A provider returning an empty result is preserved as failure"
    (with-redefs-fn {llm-call-var (fn [_ _]
                                    {:status :failed
                                     :reason :empty-response})}
      (fn []
        (let [t0      (System/currentTimeMillis)
              result  (timed-llm-attempt ::backend [] 5000)
              elapsed (- (System/currentTimeMillis) t0)]
          (is (= {:status :failed
                  :reason :empty-response}
                 result))
          (is (< elapsed 2000)
              (str "A delivered failure must return immediately (observed "
                   elapsed "ms)")))))))

(deftest auth-failure-falls-through-to-next-model
  (let [seen (atom [])]
    (with-redefs-fn {#'synth/get-synthesis-models (constantly [[:venice "bad"] [:openrouter "good"]])
                     #'synth/make-backend identity
                     #'synth/timed-llm-attempt
                     (fn [backend _ _]
                       (swap! seen conj backend)
                       (if (= [:venice "bad"] backend)
                         {:status :failed
                          :reason :exception
                          :http-status 401}
                         {:status :ok
                          :content "fallback"}))
                     #'synth/get-synthesis-retries (constantly 1)
                     #'synth/get-synthesis-retry-delay-ms (constantly 0)
                     #'synth/get-synthesis-total-timeout-ms (constantly 5000)}
      (fn []
        (let [result (#'synth/run-synthesis [])]
          (is (= "fallback" (:content result)))
          (is (= "good" (:model result)))
          (is (= [[:venice "bad"] [:openrouter "good"]] @seen)))))))

(deftest transient-failure-retries-same-model
  (let [seen (atom [])]
    (with-redefs-fn {#'synth/get-synthesis-models (constantly [[:venice "primary"] [:openrouter "fallback"]])
                     #'synth/make-backend identity
                     #'synth/timed-llm-attempt
                     (fn [backend _ _]
                       (swap! seen conj backend)
                       (if (= 1 (count @seen))
                         {:status :failed
                          :reason :exception}
                         {:status :ok
                          :content "recovered"}))
                     #'synth/get-synthesis-retries (constantly 1)
                     #'synth/get-synthesis-retry-delay-ms (constantly 0)
                     #'synth/get-synthesis-total-timeout-ms (constantly 5000)}
      (fn []
        (let [result (#'synth/run-synthesis [])]
          (is (= "recovered" (:content result)))
          (is (= "primary" (:model result)))
          (is (= [[:venice "primary"] [:venice "primary"]] @seen)))))))

(deftest synthesis-retry-knobs-read-config
  (with-redefs-fn {#'synth/synthesis-config-value
                   (fn [key]
                     ({:synthesis-max-retries "3"
                       :synthesis-retry-delay-ms "17"
                       :synthesis-timeout-ms "900"
                       :synthesis-total-timeout-ms "4500"}
                      key))}
    (fn []
      (is (= 3 (#'synth/get-synthesis-retries)))
      (is (= 17 (#'synth/get-synthesis-retry-delay-ms)))
      (is (= 900 (#'synth/get-synthesis-timeout-ms)))
      (is (= 4500 (#'synth/get-synthesis-total-timeout-ms))))))

(deftest synthesis-models-respect-configured-fallbacks
  (with-redefs-fn {#'resolve/try-resolve-sym
                   (fn [_]
                     (fn [path]
                       (get {[:models :synthesis] "primary"
                             [:models :synthesis-backend] :venice
                             [:models :synthesis-fallback-models]
                             ["fallback-a" "primary" "fallback-b"]}
                            path)))}
    (fn []
      (is (= [[:venice "primary"] [:venice "fallback-a"] [:venice "fallback-b"]]
             (#'synth/get-synthesis-models))))))
