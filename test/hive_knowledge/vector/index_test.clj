(ns hive-knowledge.vector.index-test
  "Facets for hive-knowledge.vector.index over its `m/=>` contracts.

   The test classpath carries no embedder (hive-mcp.chroma.embedding is
   absent), so every index call degrades: the HNSW index is in-memory (a
   random store id) and nothing reaches Ollama or a production store.
   reindex-all! reads the host memory facade and is left to its contract."
  (:require [clojure.test :refer [deftest is]]
            [hive-knowledge.vector.index :as vi]
            [hive-knowledge.vector.schema :as vs]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(hst/deftrifecta-from-schema stats-law
  hive-knowledge.vector.index/stats
  {:in        [:cat]
   :out       vs/IndexStats
   ;; the configured dimension and capacity are constants of the index
   :rel       (fn [_ out] (and (= 384 (:dim out)) (= 100000 (:capacity out))))
   :num-tests 20})

(hst/deftrifecta-from-schema search-similar-law
  hive-knowledge.vector.index/search-similar
  {:in        [:cat :string [:? [:maybe [:int {:min 1 :max 20}]]]]
   :out       [:vector vs/ScoredHit]
   ;; no embedder: a query never reaches the index and answers []
   :rel       (fn [_ out] (= [] out))
   :num-tests 50})

(def ^:private Entry
  [:map
   [:id [:string {:min 1}]]
   [:content [:maybe :string]]
   [:type [:maybe [:enum :note :axiom :decision]]]
   [:tags [:maybe [:vector [:enum "a" "b" "c"]]]]])

(hst/deftrifecta-from-schema index-entry-law
  hive-knowledge.vector.index/index-entry!
  {:in        [:cat Entry]
   :out       vs/IndexResult
   ;; without an embedder an entry is never indexed, and says why
   :rel       (fn [_ out] (and (false? (:indexed out))
                               (contains? #{"embedding-failed" "proximum-unavailable"}
                                          (:reason out))))
   :num-tests 50})

(deftest-golden degraded-surface-golden
  "test/golden/vector/index-degraded.edn"
  {:index     (vi/index-entry! {:id "g-1" :content "spreading activation" :type :note :tags ["kg"]})
   :search    (vi/search-similar "spreading activation" 5)
   :search-k  (vi/search-similar "anything")
   :stats     (select-keys (vi/stats) [:dim :capacity])})

(deftest ensure-index-is-idempotent-test
  (let [a (vi/ensure-index!)
        b (vi/ensure-index!)]
    (is (identical? a b))
    (is (:initialized? (vi/stats)))))
