(ns hive-knowledge.init.bridges-test
  "The memory facades of hive-knowledge.init under their contracts, with no
   embedding provider and no memory store registered (the test JVM's state):
   each answers nil/false instead of throwing. get-store and cleanup-expired!
   reach a host store and are checked only on their contract's range, never
   called, so no test touches a live memory backend."
  (:require [clojure.test :refer [deftest is]]
            [hive-knowledge.init :as init]
            [hive-schemas.test :as hst]
            [malli.core :as m]))

(defn- range-of [s]
  (-> (get-in (m/function-schemas) ['hive-knowledge.init s :schema]) m/form last))

(hst/deftrifecta-from-schema embed-text-without-provider-law
  hive-knowledge.init/embed-text
  {:in          [:maybe :string]
   :out         [:maybe [:sequential number?]]
   :rel         (fn [_ out] (nil? out))
   :golden-path "test/golden/init/embed-text-without-provider.edn"
   :num-tests   50})

(deftest embedding-not-configured-is-false
  (let [v (init/embedding-configured?)]
    (is (false? v))
    (is (m/validate (range-of 'embedding-configured?) v))))

(deftest facade-ranges-accept-their-documented-values
  (is (every? #(m/validate (range-of 'cleanup-expired!) %) [nil 0 3 {:deleted 2}]))
  (is (not (m/validate (range-of 'cleanup-expired!) "3")))
  (is (m/validate (range-of 'get-store) nil))
  (is (not (m/validate (range-of 'get-store) {:not "a store"})))
  (is (m/validate (range-of 'embed-text) (float-array [0.5 1.0])))
  (is (not (m/validate (range-of 'embed-text) "vector"))))

(deftest init-as-addon-shares-inits-report-shape
  (is (= (m/form (range-of 'init!)) (m/form (range-of 'init-as-addon!)))))
