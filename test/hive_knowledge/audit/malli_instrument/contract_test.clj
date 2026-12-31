(ns hive-knowledge.audit.malli-instrument.contract-test
  "Golden over a scoped, reversible instrument/unstrument round trip on one
   pure namespace."
  (:require [hive-knowledge.audit.malli-instrument :as mia]
            [hive-knowledge.basic-tools.compression :as compress]
            [hive-test.golden :refer [deftest-golden]]))

(deftest-golden instrument-round-trip
  "test/golden/audit/malli_instrument/round-trip.edn"
  (let [nses ['hive-knowledge.basic-tools.compression]
        on   (mia/instrument-nses! nses)
        bad  (try (apply compress/smart-truncate ["a" "not-an-int"]) :no-throw
                  (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))
        off  (mia/unstrument-nses! nses)]
    {:on  (select-keys on [:status :nses])
     :bad bad
     :off off}))
