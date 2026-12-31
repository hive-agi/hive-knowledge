(ns hive-knowledge.audit.pipeline.contract-test
  "Schema-driven facets for the pure audit pipeline steps."
  (:require [hive-knowledge.audit.pipeline :as pipeline]
            [hive-schemas.test :as hst]))

(def ^:private Finding
  [:map [:severity [:enum :error :warning :info]]
   [:category [:enum :lint :cycle :smell]]
   [:message [:enum "m" "longer message"]]
   [:location [:map [:file [:enum "a" "b"]] [:fn [:enum "f" "g"]] [:ns [:enum "x" "y"]]]]])

(hst/deftrifecta-from-schema deduplicate-law
  hive-knowledge.audit.pipeline/deduplicate
  {:in          [:vector Finding]
   :out         [:vector :map]
   :rel         (fn [in out]
                  (= (count out)
                     (count (distinct (map (juxt (comp :file :location) (comp :fn :location) :category) in)))))
   :golden-path "test/golden/audit/pipeline/deduplicate.edn"})

(hst/deftrifecta-from-schema enforce-budget-law
  hive-knowledge.audit.pipeline/enforce-budget
  {:in          [:cat [:vector {:min 1} Finding] [:int {:min 230 :max 320}]]
   :out         [:vector :map]
   :rel         (fn [[fs budget] out]
                  (and (= out (vec (take (count out) fs)))
                       (<= (+ 200 (reduce + (map #(+ 20 (count (:message %))) out))) (max 200 budget))))
   :golden-path "test/golden/audit/pipeline/enforce-budget.edn"})
