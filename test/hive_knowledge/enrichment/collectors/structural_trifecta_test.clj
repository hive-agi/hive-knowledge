(ns hive-knowledge.enrichment.collectors.structural-trifecta-test
  "Trifecta facet for the structural collector. Name-matched to the source ns
   via the `.<x>-test` rule; complements the shape deftests in structural-test."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-schemas.test :as hst]
            [hive-knowledge.enrichment.collectors.structural :as coll]
            [hive-knowledge.enrichment.data :as data]))

;; collect-structural reads files via the soft-resolved hive-shape.core port.
;; The law over its pure assembly: whatever the paths, the result is always a
;; valid L1Facts whose :file-count equals (count discovered files, capped by
;; the seed's depth preset), with :forms a vector and :ns-graph a map.
(hst/deftrifecta-from-schema collect-structural-law
  hive-knowledge.enrichment.collectors.structural/collect-structural
  {:in          [:cat [:map [:query {:optional true} [:string {:min 1}]]
                       [:paths {:optional true} [:vector :string]]
                       [:depth {:optional true} [:enum :shallow :medium :deep]]]]
   :out         data/L1Facts
   ;; L1Facts invariants hold for every input: vector forms, map ns-graph,
   ;; non-negative file-count bounded by the depth preset's file limit.
   :rel         (fn [[in] out]
                  (and (data/l1-facts? out)
                       (vector? (:forms out))
                       (map? (:ns-graph out))
                       (<= 0 (:file-count out)
                          (data/seed->file-limit {:depth (:depth in)}))))
   :golden-path "test/golden/enrichment/collect-structural.edn"
   ;; test.check size capped at 30 (the default ramp runs to 200). A generated
   ;; "" path is (java.io.File. ""), the working directory, so one case walks
   ;; the repo and outlines up to :deep's 100 files. Up to size 200 this facet
   ;; allocated 5.3 GB and peaked at 3.3 GB of heap, and the staging gate ran
   ;; out of heap (run 81672). The law is unchanged: any paths, any depth.
   ;; deftrifecta-from-schema hands :num-tests to tc/defspec as is.
   :num-tests   {:num-tests 100 :max-size 30}})

(deftest collect-structural-file-limit-law-test
  (testing "file-count never exceeds the depth preset file limit"
    (doseq [depth [:shallow :medium :deep]]
      (let [seed (data/make-seed {:query "q" :paths ["src/hive_knowledge/enrichment/"] :depth depth})
            out  (coll/collect-structural seed)]
        (is (<= (:file-count out) (data/seed->file-limit seed)))))))
