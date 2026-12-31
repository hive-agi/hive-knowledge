(ns hive-knowledge.friction.schema-test
  "Facets for the friction value objects: every schema generates, and the
   schema and the validator the store trusts (core/report-errors) agree on
   both sides of the FrictionReport boundary."
  (:require [clojure.test :refer [deftest is]]
            [malli.core :as m]
            [malli.generator :as mg]
            [hive-knowledge.friction.core :as fc]
            [hive-knowledge.friction.schema :as s]
            [hive-schemas.test :as hst]))

;; A generated FrictionReport is never refused by the validator the store
;; uses. :mutation false: the output is the single value nil, malli derives no
;; mutants of it; the negative side is the predicate facet below.
(hst/deftrifecta-from-schema valid-reports-have-no-errors
  hive-knowledge.friction.core/report-errors
  {:in        s/FrictionReport
   :out       :nil
   :mutation  false
   :num-tests 200})

(defn accepted?
  "True when the store's validator (core/report-errors) accepts R. Over
   FrictionReport it must be true, over each schema corruption false."
  [r]
  (nil? (fc/report-errors r)))

(hst/deftrifecta-predicate validator-agrees-with-the-schema
  hive-knowledge.friction.schema-test/accepted?
  {:schema s/FrictionReport})

;; Fingerprint is left out: it is an output-only :re schema that malli can
;; generate only with test.chuck, which is not on the test classpath.
(deftest every-schema-generates-what-it-validates
  (doseq [[nm sch] {'Kind s/Kind 'Cost s/Cost 'Origin s/Origin 'AgentKind s/AgentKind
                    'Status s/Status 'Resolution s/Resolution 'Text s/Text
                    'FrictionReport s/FrictionReport
                    'Tags s/Tags 'Summary s/Summary 'SummaryRead s/SummaryRead
                    'StoredEntry s/StoredEntry 'ResolveOpts s/ResolveOpts}]
    (is (every? #(m/validate sch %) (mg/sample sch {:size 20})) (str nm))))
