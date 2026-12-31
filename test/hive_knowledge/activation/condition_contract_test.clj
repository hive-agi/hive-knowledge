(ns hive-knowledge.activation.condition-contract-test
  "Schema-driven facets for `activation.condition`: `valid?` refuses exactly
   the condition maps naming an unknown key with a non-nil value."
  (:require [hive-knowledge.activation.condition]
            [hive-schemas.test :as hst]))

(def ^:private WhenIn
  ;; a known key always, and an unknown :bogus about half the time, so the
  ;; seeded golden cases reach both answers rather than only `true`
  [:map
   [:tool [:set [:enum "code" "fs"]]]
   [:bogus {:optional true} [:enum 1 2]]])

(hst/deftrifecta-from-schema valid-law
  hive-knowledge.activation.condition/valid?
  {:in          WhenIn
   :out         :boolean
   :rel         (fn [in out] (= out (not (contains? in :bogus))))
   :golden-path "test/golden/activation/condition-valid.edn"
   :num-tests   200})
