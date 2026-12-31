;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.broker.config
  "Typed config for the hive-weave resource broker (budget gate + heap sentinel).

   Per an earlier design decision the hive-di defconfig for the broker
   lives in CONSUMERS, not in hive-weave: hive-weave stays a plain library whose
   `start-broker!` takes an opts map, and each consumer owns its env contract.

   Pure: this namespace only resolves config and maps it to the opts map
   `hive-weave.broker/start-broker!` accepts. It never starts a broker.

   Resolution priority (highest -> lowest, mirrors hive-knowledge.memory.config):
     caller-overrides > env var > defconfig :default

   Env contract:
     HIVE_KN_BROKER_CAPACITY_MIB    - budget gate capacity in MiB      (4096)
     HIVE_KN_BROKER_TIMEOUT_MS      - budget gate default timeout      (30000)
     HIVE_KN_HEAP_INTERVAL_MS       - heap sentinel sample interval    (1000)
     HIVE_KN_HEAP_LOW               - heap low watermark fraction      (0.70)
     HIVE_KN_HEAP_HIGH              - heap high watermark fraction     (0.85)
     HIVE_KN_HEAP_CRIT              - heap critical watermark fraction (0.95)
     HIVE_KN_HIGH_TIMEOUT_MULT      - timeout multiplier at :high      (2.0)
     HIVE_KN_CRIT_RETRY_AFTER_MS    - retry hint when :critical        (1000)"
  (:require [hive-di.core :refer [defconfig env]]
            [malli.core :as m]))

(defconfig BrokerConfig
  :budget-capacity-mib
  (env "HIVE_KN_BROKER_CAPACITY_MIB"
       :default 4096
       :type    :int
       :doc     "Budget gate capacity, in MiB.")
  :budget-timeout-ms
  (env "HIVE_KN_BROKER_TIMEOUT_MS"
       :default 30000
       :type    :int
       :doc     "Budget gate default acquire timeout, in ms.")
  :heap-interval-ms
  (env "HIVE_KN_HEAP_INTERVAL_MS"
       :default 1000
       :type    :int
       :doc     "Heap sentinel sampling interval, in ms.")
  :heap-low-mark
  (env "HIVE_KN_HEAP_LOW"
       :default 0.70
       :type    :double
       :doc     "Heap fraction below which pressure returns to :normal.")
  :heap-high-mark
  (env "HIVE_KN_HEAP_HIGH"
       :default 0.85
       :type    :double
       :doc     "Heap fraction at which pressure becomes :high.")
  :heap-critical-mark
  (env "HIVE_KN_HEAP_CRIT"
       :default 0.95
       :type    :double
       :doc     "Heap fraction at which pressure becomes :critical.")
  :high-timeout-multiplier
  (env "HIVE_KN_HIGH_TIMEOUT_MULT"
       :default 2.0
       :type    :double
       :doc     "Timeout multiplier applied to submissions while heap is :high.")
  :critical-retry-after-ms
  (env "HIVE_KN_CRIT_RETRY_AFTER_MS"
       :default 1000
       :type    :int
       :doc     "Retry-after hint returned when a submission is rejected at :critical."))

(defn resolve-broker-config
  "Resolve BrokerConfig. Returns hive-dsl Result.

   Priority: caller-overrides > env > :default.

   Opts: :caller-overrides (default {}), :env-fn (default System/getenv).
   Type mismatch -> :err (no nil-mask)."
  ([] (resolve-broker-config {}))
  ([{:keys [caller-overrides env-fn] :or {caller-overrides {}}}]
   (resolve-BrokerConfig caller-overrides
                         (cond-> {} env-fn (assoc :env-fn env-fn)))))

(defn broker-opts
  "Pure: resolved BrokerConfig map -> the opts map for
   `hive-weave.broker/start-broker!` (:gate-opts :sentinel-opts :policy-opts)."
  [{:keys [budget-capacity-mib budget-timeout-ms heap-interval-ms
           heap-low-mark heap-high-mark heap-critical-mark
           high-timeout-multiplier critical-retry-after-ms]}]
  {:gate-opts     {:capacity   budget-capacity-mib
                   :unit       :mib
                   :timeout-ms budget-timeout-ms
                   :name       "broker-gate"}
   :sentinel-opts {:name        "broker-heap"
                   :interval-ms heap-interval-ms
                   :watermarks  {:low-mark      heap-low-mark
                                 :high-mark     heap-high-mark
                                 :critical-mark heap-critical-mark}}
   :policy-opts   {:high-timeout-multiplier high-timeout-multiplier
                   :critical-retry-after-ms critical-retry-after-ms}})

(def ^:private ResolvedBrokerConfig
  [:map
   [:budget-capacity-mib :int] [:budget-timeout-ms :int] [:heap-interval-ms :int]
   [:heap-low-mark number?] [:heap-high-mark number?] [:heap-critical-mark number?]
   [:high-timeout-multiplier number?] [:critical-retry-after-ms :int]])

(def ^:private ConfigResult
  [:or [:map [:ok ResolvedBrokerConfig]]
   [:map [:error :keyword] [:errors {:optional true} [:sequential :map]]]])

(m/=> resolve-broker-config
      [:function
       [:=> [:cat] ConfigResult]
       [:=> [:cat [:map [:caller-overrides {:optional true} [:maybe :map]]
                   [:env-fn {:optional true}
                    [:maybe [:fn {:gen/return {}} ifn?]]]]]
        ConfigResult]])

(m/=> broker-opts
      [:=> [:cat ResolvedBrokerConfig]
       [:map
        [:gate-opts [:map [:capacity :int] [:unit [:= :mib]] [:timeout-ms :int]
                     [:name [:= "broker-gate"]]]]
        [:sentinel-opts [:map [:name [:= "broker-heap"]] [:interval-ms :int]
                         [:watermarks [:map [:low-mark number?] [:high-mark number?]
                                       [:critical-mark number?]]]]]
        [:policy-opts [:map [:high-timeout-multiplier number?]
                       [:critical-retry-after-ms :int]]]]])
