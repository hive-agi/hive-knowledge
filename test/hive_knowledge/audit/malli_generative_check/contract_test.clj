(ns hive-knowledge.audit.malli-generative-check.contract-test
  "Golden over check-nses! scoped (:only) to two PURE contracted fns, so the
   generative check invokes nothing effectful."
  (:require [hive-knowledge.audit.malli-generative-check :as gc]
            [hive-test.golden :refer [deftest-golden]]))

(deftest-golden scoped-pure-check
  "test/golden/audit/malli_generative_check/scoped.edn"
  (-> (gc/check-nses! ['hive-knowledge.basic-tools.format]
                      :only ['format-file-brief 'format-provenance-section])
      (select-keys [:status :nses :checked-fn-count])))
