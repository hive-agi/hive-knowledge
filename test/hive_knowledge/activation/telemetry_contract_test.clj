(ns hive-knowledge.activation.telemetry-contract-test
  "Golden over the conversion ledger: the first offer's baseline is kept,
   unknown rows are reported apart from unconverted ones, and the rate is
   computed over measurable rows only."
  (:require [clojure.test :refer [use-fixtures]]
            [hive-knowledge.activation.telemetry :as tel]
            [hive-test.golden :refer [deftest-golden]]))

(use-fixtures :each (fn [t] (tel/reset!) (t) (tel/reset!)))

(def ^:private now-access
  {"read" 5 "cold" 2 "no-base" 1})

(deftest-golden conversion-golden
  "test/golden/activation/telemetry-conversion.edn"
  (do (tel/record-offers! "c1" 1 [{:id "read" :access 2} {:id "cold" :access 2}
                                  {:id "no-base"} {:id "gone" :access 0}])
      (tel/record-offers! "c2" 4 [{:id "read" :access 4} nil {:access 1}])
      {:snapshot (into (sorted-map)
                       (map (fn [[id row]] [id (update row :callers (comp vec sort))]))
                       (tel/snapshot))
       :report   (tel/conversion-report now-access)
       :summary  (tel/summary now-access)
       :empty    (do (tel/reset!) (tel/summary now-access))}))
