(ns hive-knowledge.activation.resolver-contract-test
  "Schema-driven facets for `activation.resolver`: the strategy a goal asks
   for, and the total answers with no store configured."
  (:require [clojure.test :refer [use-fixtures]]
            [hive-knowledge.activation.resolver :as resolver]
            [hive-schemas.test :as hst]
            [hive-spi.memory.registry :as mp]
            [hive-test.golden :refer [deftest-golden]]))

(hst/deftrifecta-from-schema goal-kind-law
  hive-knowledge.activation.resolver/goal-kind
  {:in          [:maybe [:map [:kind {:optional true} [:enum :logic :spread :embedding]]
                         [:tags {:optional true} [:vector [:enum "x"]]]]]
   :out         :keyword
   :rel         (fn [goal out] (= out (or (:kind goal) :logic)))
   :golden-path "test/golden/activation/resolver-goal-kind.edn"
   :num-tests   100})

(defn- without-store [t]
  (let [prior (when (mp/store-set?) (mp/get-store))]
    (try (mp/reset-registry!) (t)
         (finally (when prior (mp/set-store! prior))))))

(use-fixtures :each without-store)

(deftest-golden storeless-resolution-golden
  "test/golden/activation/resolver-storeless.edn"
  {:seed-ids      (resolver/seed-ids {:tags ["carto"] :type :axiom})
   :logic         (resolver/resolve-ids {:tags ["carto"]} 3)
   :unknown-kind  (resolver/resolve-ids {:kind :no-such-strategy} 3)})
