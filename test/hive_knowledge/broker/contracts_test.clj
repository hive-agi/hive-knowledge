(ns hive-knowledge.broker.contracts-test
  "Trifecta for the pure `transition-entry` and the port-driven lifecycle of
   `shutdown-broker!` / `broker-stats` (stub start/stop ports, no sentinel)."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [hive-knowledge.broker :as broker]
            [hive-schemas.test :as hst]))

(use-fixtures :each
  (fn [t]
    (broker/shutdown-broker! {:stop-fn identity})
    (try (t) (finally (broker/shutdown-broker! {:stop-fn identity})))))

(def ^:private Sample
  [:maybe [:map [:fraction [:double {:min 0.0 :max 1.0}]]
           [:used :int] [:max :int] [:total :int] [:free :int]]])

(hst/deftrifecta-from-schema transition-entry-law
  hive-knowledge.broker/transition-entry
  {:in          [:cat [:maybe broker/HeapState] [:maybe broker/HeapState] Sample]
   :out         broker/TransitionEntry
   :rel         (fn [[prev new sample] out]
                  (and (= :broker/heap-transition (:event out))
                       (= prev (:from out))
                       (= new (:to out))
                       (= (select-keys sample [:fraction :used :max :total :free])
                          (into {} (remove (comp nil? val))
                                (select-keys out [:fraction :used :max :total :free])))))
   :golden-path "test/golden/broker/transition-entry.edn"
   :num-tests   150})

(deftest shutdown-is-false-without-a-broker
  (is (false? (broker/shutdown-broker! {:stop-fn (fn [_] (throw (AssertionError. "no broker")))})))
  (is (nil? (broker/broker-stats))))

(deftest broker-stats-is-nil-for-non-brokers
  (is (nil? (broker/broker-stats nil)))
  (is (nil? (broker/broker-stats {:id 1}))))
