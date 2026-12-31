;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.broker.telemetry-test
  "Broker telemetry: nil-safe `broker-stats` and the `heap-observe!` transition
   logger. Ports only (`:log-fn`, `:start-fn`), no with-redefs."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-knowledge.broker :as broker]
            [hive-weave.broker :as weave-broker]
            [hive-weave.heap :as heap]
            [taoensso.timbre :as log]))

(use-fixtures :each
  (fn [t]
    (broker/shutdown-broker! {:stop-fn identity})
    (try (t) (finally (broker/shutdown-broker! {:stop-fn identity})))))

(def ^:private sample
  (heap/->HeapSample 900 1000 950 50 0.9 1234))

;; ---- broker-stats -----------------------------------------------------------

(deftest broker-stats-is-nil-safe
  (testing "no broker started yet"
    (is (nil? (broker/broker-stats))))
  (testing "nil and non-broker values"
    (is (nil? (broker/broker-stats nil)))
    (is (nil? (broker/broker-stats :a-stub-broker)))))

(deftest broker-stats-reads-a-live-broker
  (let [b (weave-broker/start-broker! {:sentinel-opts {:name "t-stats" :interval-ms 60000}})]
    (try
      (let [stats (broker/broker-stats b)]
        (is (= #{:gate :heap} (set (keys stats))))
        (is (= :normal (-> stats :heap :state))))
      (finally (weave-broker/stop-broker! b)))))

(deftest broker-stats-zero-arity-reads-the-singleton
  (let [b (broker/broker {:start-fn weave-broker/start-broker!})]
    (try
      (is (= (-> (weave-broker/broker-stats b) :heap :name)
             (-> (broker/broker-stats) :heap :name)))
      (finally (broker/shutdown-broker!)))))

;; ---- transition entry (pure) ------------------------------------------------

(deftest transition-entry-carries-states-and-heap-stats
  (is (= {:event    :broker/heap-transition
          :from     :normal
          :to       :high
          :fraction 0.9
          :used     900
          :max      1000
          :total    950
          :free     50}
         (broker/transition-entry :normal :high sample))))

(deftest transition-entry-tolerates-nil-sample
  (is (= {:event :broker/heap-transition :from :high :to :normal
          :fraction nil :used nil :max nil :total nil :free nil}
         (broker/transition-entry :high :normal nil))))

;; ---- heap-observe! ----------------------------------------------------------

(deftest heap-observe-is-nil-safe-on-stub-brokers
  (is (nil? (broker/heap-observe! nil)))
  (is (= :a-broker (broker/heap-observe! :a-broker)))
  (is (= {:id 1} (broker/heap-observe! {:id 1}))))

(deftest heap-observe-logs-a-real-sentinel-transition
  (let [seen (promise)
        ;; watermarks above 1.0: every tick reads fraction < low-mark, so a
        ;; sentinel starting :critical must transition to :normal on tick 1.
        b    (weave-broker/start-broker!
              {:sentinel-opts {:name        "t-observe"
                               :interval-ms 200
                               :start-state :critical
                               :watermarks  {:low-mark 2.0 :high-mark 3.0 :critical-mark 4.0}}})]
    (try
      (is (identical? b (broker/heap-observe! b {:log-fn #(deliver seen %)})))
      (let [entry (deref seen 5000 ::timeout)]
        (is (not= ::timeout entry))
        (is (= :broker/heap-transition (:event entry)))
        (is (= [:critical :normal] [(:from entry) (:to entry)]))
        (is (number? (:fraction entry)))
        (is (pos? (:max entry))))
      (finally (weave-broker/stop-broker! b)))))

(deftest make-broker-registers-the-observer
  (let [seen (promise)
        opts {:sentinel-opts {:name "t-make" :interval-ms 200 :start-state :critical
                              :watermarks {:low-mark 2.0 :high-mark 3.0 :critical-mark 4.0}}}
        b    (broker/make-broker {:budget-capacity-mib 64 :budget-timeout-ms 500
                                  :heap-interval-ms 200 :heap-low-mark 0.7
                                  :heap-high-mark 0.85 :heap-critical-mark 0.95
                                  :high-timeout-multiplier 2.0 :critical-retry-after-ms 1000}
                                 {:start-fn (fn [_] (weave-broker/start-broker! opts))
                                  :log-fn   #(deliver seen %)})]
    (try
      (is (= [:critical :normal] ((juxt :from :to) (deref seen 5000 {}))))
      (finally (weave-broker/stop-broker! b)))))

(deftest default-logger-emits-at-info
  (let [levels (atom [])]
    (log/with-merged-config
      {:min-level :trace
       :appenders {:capture {:enabled? true
                             :fn       (fn [d] (swap! levels conj (:level d)))}}}
      (broker/log-transition! (broker/transition-entry :normal :critical sample)))
    (is (some #{:info} @levels))))
