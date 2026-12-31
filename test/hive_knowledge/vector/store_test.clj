(ns hive-knowledge.vector.store-test
  "Facets for hive-knowledge.vector.store, a protocol-only namespace.

   No IVectorStore implementation lives in this repo (backends such as
   hive-qdrant implement it and run store-contract-test with their own
   factory), so the facet here is a drift golden: the protocol sentinel and
   every method's arglist. A signature change fails this golden and must be
   made deliberately, together with the sentinel."
  (:require [clojure.test :refer [deftest is]]
            [hive-knowledge.vector.store :as ivs]
            [hive-test.golden :refer [deftest-golden]]))

(defn- protocol-surface
  "Method name -> arglists, sorted, as plain EDN."
  [protocol]
  (into (sorted-map)
        (map (fn [[k {:keys [arglists]}]] [k (mapv #(mapv str %) arglists)]))
        (:sigs protocol)))

(deftest-golden protocol-surface-golden
  "test/golden/vector/store-protocol-surface.edn"
  {:sentinel ivs/IVectorStore-sentinel
   :methods  (protocol-surface ivs/IVectorStore)})

(deftest sentinel-is-v1-test
  (is (= :hive-knowledge.vector.store/v1 ivs/IVectorStore-sentinel)))
