(ns hive-knowledge.enrichment.envelope-test
  "Facets for hive-knowledge.enrichment.envelope over its `m/=>` contract.

   The test classpath has no embedder, no host session store and no KG
   neighbourhood for random seeds, so enrich! runs the whole IO sandwich in its
   degraded shape: every collector answers empty and the pipeline still
   produces an EnrichedContext."
  (:require [clojure.test :refer [deftest is]]
            [hive-knowledge.enrichment.data :as data]
            [hive-knowledge.enrichment.envelope :as env]
            [hive-schemas.test :as hst]))

(def ^:private SeedIn
  "A refinement of data/Seed (every value validates as one) over paths that
   hold no source, so the run stays off the real tree."
  [:map
   [:type [:= :hive-knowledge.enrichment.data/seed]]
   [:query [:string {:min 1 :max 40}]]
   [:scope :nil]
   [:paths [:vector [:enum "/nonexistent/a" "/nonexistent/b"]]]
   [:depth [:enum :shallow :medium :deep]]
   [:budget [:int {:min 100 :max 10000}]]])

(hst/deftrifecta-from-schema enrich-law
  hive-knowledge.enrichment.envelope/enrich!
  {:in        [:cat SeedIn]
   :out       data/EnrichedContext
   ;; degraded run: the seed rides through, no node ids, no ctx-refs stored
   :rel       (fn [[seed] out] (and (= seed (:seed out)) (= [] (:kg-node-ids out))))
   :num-tests 15})

(deftest degraded-enrich-still-answers-a-context
  (let [out (env/enrich! (data/make-seed {:query "IAddon system" :paths []}))]
    (is (data/enriched-context? out))
    (is (string? (:summary out)))))
