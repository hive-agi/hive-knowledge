(ns hive-knowledge.enrichment.collectors.references-test
  "Facet tests for the references collector (call-site graph ACL).
   The kondo/analysis bridge is soft-resolved; the golden pins the
   graceful-degradation and dedup shapes."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-schemas.test :as hst]
            [hive-knowledge.enrichment.collectors.references :as refs]
            [hive-knowledge.enrichment.data :as data]))

;; collect-references is an IO boundary (kondo analysis via requiring-resolve).
;; The pure part worth a property is: given any seed and any L1-forms map, the
;; result is always a vector of call-site maps, deduplicated on [caller callee].
;; When the analysis bridge is absent the vector is empty (graceful degradation).
(hst/deftrifecta-from-schema collect-references-law
  hive-knowledge.enrichment.collectors.references/collect-references
  {:in          [:cat [:map [:depth {:optional true} [:maybe [:enum :shallow :medium :deep]]]]
                 [:map [:forms {:optional true} [:vector :map]]]]
   :out         [:vector [:map [:caller :string] [:callee :string] [:file :any] [:line :any]]]
   ;; every output row carries caller+callee; rows are deduplicated on the pair
   :rel         (fn [[_seed _forms] out]
                  (and (every? #(and (string? (:caller %)) (string? (:callee %))) out)
                       (= (count out) (count (distinct (map (juxt :caller :callee) out))))))
   :golden-path "test/golden/enrichment/collect-references.edn"
   :num-tests   100})

(deftest collect-references-empty-forms-test
  (testing "no forms yields no call-sites (no analysis queries issued)"
    (let [seed (data/make-seed {:query "q"})
          out  (refs/collect-references seed {:forms []})]
      (is (= [] out)))))

(deftest collect-references-graceful-degradation-test
  (testing "when neither analysis bridge resolves, returns empty vec"
    ;; On the test classpath hive-mcp.tools.analysis IS resolvable (test dep),
    ;; so this only asserts the shape contract holds either way.
    (let [seed (data/make-seed {:query "q"})
          out  (refs/collect-references seed {:forms [{:type "defn" :name "f" :ns "a.b"
                                                      :complexity {:total 5}}]})]
      (is (vector? out))
      (is (every? #(and (string? (:caller %)) (string? (:callee %))) out)))))
