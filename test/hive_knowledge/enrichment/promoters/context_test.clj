(ns hive-knowledge.enrichment.promoters.context-test
  "Facet tests for the L2->L3 context promoter (Chroma memory ACL).
   The Chroma port and keyword extractor are soft-resolved; the golden pins the
   degradation shape, the property pins the L3Context assembly law."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-schemas.test :as hst]
            [hive-knowledge.enrichment.data :as data]
            [hive-knowledge.enrichment.promoters.context :as ctx]))

;; promote-to-l3 is an IO boundary (Chroma via requiring-resolve, keyword
;; extraction via requiring-resolve). The pure law over its assembly: output
;; is always a valid L3Context; every ranked entry carries a :score double;
;; decisions/conventions are capped at 10, axioms at 5; every kept entry has
;; score > 0.05.
(hst/deftrifecta-from-schema promote-to-l3-law
  hive-knowledge.enrichment.promoters.context/promote-to-l3
  {:in          [:cat
                 ;; :query must be a string: when agent.context/extract-domain-keywords
                 ;; resolves (always, on this classpath) it seqs the query and throws
                 ;; on non-strings. The docstring says Seed map, and data/SeedInput
                 ;; requires [:query [:string {:min 1}]].
                 [:map [:query :string]
                       [:scope {:optional true} :any]
                       [:project-id {:optional true} :any]]
                 [:map [:forms {:optional true} [:vector :map]]]
                 [:map [:subgraph {:optional true} [:map-of :any :double]]]]
   :out         data/L3Context
   :rel         (fn [[_seed _l1 _l2] out]
                  (and (data/l3-context? out)
                       (<= (count (:decisions out)) 10)
                       (<= (count (:conventions out)) 10)
                       (<= (count (:axioms out)) 5)
                       (every? (fn [e] (and (double? (:score e)) (> (:score e) 0.05)))
                               (concat (:decisions out) (:conventions out) (:axioms out)))))
   :golden-path "test/golden/enrichment/promote-to-l3.edn"
   :num-tests   100})

(deftest promote-to-l3-degraded-shape-test
  (testing "with no Chroma and no keyword extractor, L3Context is empty but valid"
    (let [out (ctx/promote-to-l3 (data/make-seed {:query "malli contracts"})
                                 (data/make-l1-facts {})
                                 (data/make-l2-relations {}))]
      (is (data/l3-context? out))
      (is (vector? (:decisions out)))
      (is (vector? (:conventions out)))
      (is (vector? (:axioms out)))
      (is (vector? (:exemplars out))))))
