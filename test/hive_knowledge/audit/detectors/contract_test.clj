(ns hive-knowledge.audit.detectors.contract-test
  "Schema-driven facets for the pure audit detectors: each detector maps
   collected data to one Finding per offending input."
  (:require [hive-knowledge.audit.detectors :as det]
            [hive-schemas.test :as hst]))

(def ^:private Finding
  [:map [:category :keyword] [:severity [:enum :error :warning :info]]
   [:location :map] [:message :string]])

(hst/deftrifecta-from-schema god-namespaces-law
  hive-knowledge.audit.detectors/detect-god-namespaces
  {:in          [:cat [:vector [:map [:ns [:enum "a.core" "b.util" "c.big"]]
                                [:var-count [:int {:min 0 :max 60}]]]]
                 [:map [:max-public-vars [:int {:min 0 :max 8}]]]]
   :out         [:vector Finding]
   :rel         (fn [[stats opts] out]
                  (let [mx (:max-public-vars opts 30)]
                    (and (= (count out) (count (filter #(> (:var-count %) mx) stats)))
                         (every? #(= :god-ns (:category %)) out))))
   :golden-path "test/golden/audit/detectors/god-namespaces.edn"})

(hst/deftrifecta-from-schema lint-issues-law
  hive-knowledge.audit.detectors/detect-lint-issues
  {:in          [:vector [:map [:message [:enum "unused" "arity"]]
                          [:filename [:enum "src/a.clj" "src/b/c.clj"]]
                          [:row [:int {:min 1 :max 99}]]
                          [:level [:enum :error :warning :info "error" "warning"]]]]
   :out         [:vector Finding]
   :rel         (fn [in out]
                  (and (= (count out)
                          (count (filter #(#{:error :warning "error" "warning"} (:level %)) in)))
                       (every? #(= :lint (:category %)) out)))
   :golden-path "test/golden/audit/detectors/lint-issues.edn"})

(hst/deftrifecta-from-schema cycles-law
  hive-knowledge.audit.detectors/detect-cycles
  {:in          [:map [:cycles [:vector [:set {:min 1} [:enum 'a.x 'b.y 'c.z 'd.w]]]]]
   :out         [:vector Finding]
   :rel         (fn [in out]
                  (and (= (count out) (count (:cycles in)))
                       (every? #(= :error (:severity %)) out)))
   :golden-path "test/golden/audit/detectors/cycles.edn"})
