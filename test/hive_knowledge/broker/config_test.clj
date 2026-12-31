;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.broker.config-test
  "Contract + property tests for BrokerConfig and the broker factory/singleton.

   No broker is ever started for real: `make-broker` / `broker` take
   `:start-fn` / `:stop-fn` ports, and the tests hand them stubs (no
   with-redefs on concretions)."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.test.check.generators :as gen]
            [hive-di.testing :as ditest]
            [hive-dsl.result :as r]
            [hive-knowledge.broker :as broker]
            [hive-knowledge.broker.config :as cfg]
            [hive-test.trifecta :refer [deftrifecta]]))

(use-fixtures :each
  (fn [t]
    (broker/shutdown-broker! {:stop-fn identity})
    (try (t) (finally (broker/shutdown-broker! {:stop-fn identity})))))

;; ---- Auto-generated property tests ----------------------------------------

(ditest/defconfig-tests BrokerConfig cfg/BrokerConfig-fields
  :num-tests 100)

;; ---- broker-opts trifecta ---------------------------------------------------

(def ^:private default-config
  {:budget-capacity-mib 4096 :budget-timeout-ms 30000 :heap-interval-ms 1000
   :heap-low-mark 0.70 :heap-high-mark 0.85 :heap-critical-mark 0.95
   :high-timeout-multiplier 2.0 :critical-retry-after-ms 1000})

(def ^:private broker-opts-cases
  {:defaults       default-config
   :small-budget   (assoc default-config :budget-capacity-mib 64 :budget-timeout-ms 500)
   :tight-heap     (assoc default-config :heap-low-mark 0.5 :heap-high-mark 0.6
                          :heap-critical-mark 0.7 :heap-interval-ms 50)
   :slow-retry     (assoc default-config :high-timeout-multiplier 4.0
                          :critical-retry-after-ms 9000)})

(def ^:private gen-config
  (gen/let [cap  (gen/choose 1 65536)
            tmo  (gen/choose 1 600000)
            ivl  (gen/choose 1 60000)
            low  (gen/elements [0.1 0.5 0.7])
            high (gen/elements [0.75 0.85])
            crit (gen/elements [0.9 0.95 0.99])
            mult (gen/elements [1.0 2.0 3.5])
            retr (gen/choose 1 60000)]
    {:budget-capacity-mib cap :budget-timeout-ms tmo :heap-interval-ms ivl
     :heap-low-mark low :heap-high-mark high :heap-critical-mark crit
     :high-timeout-multiplier mult :critical-retry-after-ms retr}))

(defn- broker-opts-law
  "Output carries exactly the three start-broker! option groups, in MiB."
  [out]
  (and (= #{:gate-opts :sentinel-opts :policy-opts} (set (keys out)))
       (= :mib (-> out :gate-opts :unit))
       (= #{:low-mark :high-mark :critical-mark}
          (set (keys (-> out :sentinel-opts :watermarks))))))

(deftrifecta broker-opts-contract
  hive-knowledge.broker.config/broker-opts
  {:golden-path "test/golden/broker/broker-opts.edn"
   :cases       broker-opts-cases
   :gen         gen-config
   :pred        broker-opts-law
   :num-tests   200
   :mutations   [["drops-sentinel" (fn [c] (dissoc (cfg/broker-opts c) :sentinel-opts))]
                 ["bytes-not-mib"  (fn [c] (assoc-in (cfg/broker-opts c) [:gate-opts :unit] :bytes))]
                 ["no-watermarks"  (fn [c] (assoc-in (cfg/broker-opts c) [:sentinel-opts :watermarks] {}))]]})

(deftest broker-opts-maps-every-field
  (let [c {:budget-capacity-mib 11 :budget-timeout-ms 22 :heap-interval-ms 33
           :heap-low-mark 0.1 :heap-high-mark 0.2 :heap-critical-mark 0.3
           :high-timeout-multiplier 4.0 :critical-retry-after-ms 55}]
    (is (= {:gate-opts     {:capacity 11 :unit :mib :timeout-ms 22 :name "broker-gate"}
            :sentinel-opts {:name "broker-heap" :interval-ms 33
                            :watermarks {:low-mark 0.1 :high-mark 0.2 :critical-mark 0.3}}
            :policy-opts   {:high-timeout-multiplier 4.0 :critical-retry-after-ms 55}}
           (cfg/broker-opts c)))))

;; ---- Resolution -------------------------------------------------------------

(deftest defaults-only-resolves-on-empty-env
  (let [result (cfg/resolve-broker-config {:env-fn (constantly nil)})]
    (is (r/ok? result))
    (is (= default-config (:ok result)))))

(deftest env-overrides-default
  (let [env    {"HIVE_KN_BROKER_CAPACITY_MIB" "128"
                "HIVE_KN_HEAP_HIGH"           "0.8"
                "HIVE_KN_HIGH_TIMEOUT_MULT"   "3.5"}
        result (cfg/resolve-broker-config {:env-fn #(get env %)})]
    (is (r/ok? result))
    (is (= 128 (-> result :ok :budget-capacity-mib)))
    (is (= 0.8 (-> result :ok :heap-high-mark)))
    (is (= 3.5 (-> result :ok :high-timeout-multiplier)))
    (is (= 30000 (-> result :ok :budget-timeout-ms)) "untouched fields keep defaults")))

(deftest caller-overrides-win-over-env
  (let [result (cfg/resolve-broker-config
                {:caller-overrides {:budget-capacity-mib 7}
                 :env-fn           #(get {"HIVE_KN_BROKER_CAPACITY_MIB" "128"} %)})]
    (is (r/ok? result))
    (is (= 7 (-> result :ok :budget-capacity-mib)))))

(deftest unparsable-int-yields-err
  (let [result (cfg/resolve-broker-config
                {:env-fn #(get {"HIVE_KN_BROKER_CAPACITY_MIB" "lots"} %)})]
    (is (r/err? result) "a type mismatch errors rather than silently defaulting")))

;; ---- Factory + single instance ----------------------------------------------

(deftest make-broker-passes-mapped-opts-to-start-fn
  (let [seen (atom nil)
        b    (broker/make-broker default-config
                                 {:start-fn (fn [opts] (reset! seen opts) :a-broker)})]
    (is (= :a-broker b))
    (is (= (cfg/broker-opts default-config) @seen))))

(deftest broker-is-lazy-and-single-instance
  (let [starts (atom 0)
        start  (fn [_] (swap! starts inc) {:id @starts})]
    (testing "nothing starts until first call"
      (is (zero? @starts)))
    (let [a (broker/broker {:start-fn start})
          b (broker/broker {:start-fn start})]
      (is (identical? a b))
      (is (= 1 @starts)))
    (testing "shutdown stops it once and re-arms the lazy init"
      (let [stopped (atom [])]
        (is (true? (broker/shutdown-broker! {:stop-fn #(swap! stopped conj %)})))
        (is (= [{:id 1}] @stopped))
        (is (false? (broker/shutdown-broker! {:stop-fn #(swap! stopped conj %)})))
        (is (= {:id 2} (broker/broker {:start-fn start})))))))

(deftest broker-uses-config-from-resolve-fn
  (let [seen (atom nil)]
    (broker/broker {:resolve-fn (fn []
                                  (cfg/resolve-broker-config
                                   {:env-fn #(get {"HIVE_KN_BROKER_CAPACITY_MIB" "32"} %)}))
                    :start-fn   (fn [opts] (reset! seen opts) :b)})
    (is (= 32 (-> @seen :gate-opts :capacity)))))

(deftest broker-throws-on-unresolvable-config
  (let [ex (try (broker/broker {:resolve-fn #(r/err :config/boom {})
                                :start-fn   (fn [_] (throw (AssertionError. "must not start")))})
                nil
                (catch clojure.lang.ExceptionInfo e e))]
    (is (some? ex))
    (is (= :broker/config-invalid (:type (ex-data ex))))))
