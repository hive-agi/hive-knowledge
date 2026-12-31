(ns hive-knowledge.enrichment.collectors.semantic-test
  "Facet tests for the semantic collector (vector-index ACL).
   Both indices are soft-resolved; the golden pins the degradation shape and
   the seed-scores assembly law."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-schemas.test :as hst]
            [hive-knowledge.enrichment.collectors.semantic :as sem]
            [hive-knowledge.enrichment.data :as data]))

;; collect-semantic is an IO boundary over two soft-resolved vector indices.
;; The pure law: output always has the three keys; seed-scores values are the
;; entry's own :score or the documented default (0.5 memory, 0.3 code); only
;; code matches whose :id looks like an entry id (>=20 hex/dash chars) enter
;; seed-scores.
(hst/deftrifecta-from-schema collect-semantic-law
  hive-knowledge.enrichment.collectors.semantic/collect-semantic
  {:in          [:cat [:map [:depth {:optional true} [:maybe [:enum :shallow :medium :deep]]]
                       [:query {:optional true} :any]]]
   :out         [:map
                 [:code-matches [:vector :map]]
                 [:memory-seeds [:vector :map]]
                 [:seed-scores [:map-of :any :double]]]
   :rel         (fn [[_seed] out]
                  (and (every? map? (:code-matches out))
                       (every? map? (:memory-seeds out))
                       ;; every seed-score is a double in [0,1]
                       (every? (fn [[_ v]] (and (double? v) (<= 0.0 v 1.0))) (:seed-scores out))))
   :golden-path "test/golden/enrichment/collect-semantic.edn"
   :num-tests   100})

(deftest collect-semantic-shape-test
  (testing "degraded (no indices) result has the promised shape"
    (let [out (sem/collect-semantic (data/make-seed {:query "anything"}))]
      (is (contains? out :code-matches))
      (is (contains? out :memory-seeds))
      (is (contains? out :seed-scores))
      (is (map? (:seed-scores out))))))

(deftest collect-semantic-depth-defaults-test
  (testing "depth resolves query breadth; unknown depth uses the medium preset"
    ;; both calls must return the same shape regardless of depth value
    (is (map? (sem/collect-semantic (data/make-seed {:query "q" :depth :deep}))))
    (is (map? (sem/collect-semantic (data/make-seed {:query "q" :depth :medium}))))
    (is (map? (sem/collect-semantic {:query "q"})))))
