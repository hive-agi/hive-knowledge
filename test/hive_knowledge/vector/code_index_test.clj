(ns hive-knowledge.vector.code-index-test
  "Facets for hive-knowledge.vector.code-index over its `m/=>` contracts.

   The test classpath carries no embedder, so index calls degrade and the
   in-memory HNSW index stays empty. reindex-project! walks a TEMP directory
   only. Pinned: :reindexed-files counts every source file walked, even when
   index-file! failed for it."
  (:require [clojure.test :refer [deftest is]]
            [hive-knowledge.vector.code-index :as ci]
            [hive-knowledge.vector.schema :as vs]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private degraded?
  (fn [out] (and (false? (:indexed out))
                 (contains? #{"embedding-failed" "proximum-unavailable"} (:reason out)))))

(hst/deftrifecta-from-schema index-function-law
  hive-knowledge.vector.code-index/index-function!
  {:in        [:cat [:map
                     [:fn-name [:string {:min 1}]]
                     [:ns-name [:maybe [:string {:min 1}]]]
                     [:docstring [:maybe :string]]
                     [:arglists [:vector :string]]]]
   :out       vs/IndexResult
   :rel       (fn [_ out] (degraded? out))
   :num-tests 50})

(hst/deftrifecta-from-schema index-file-law
  hive-knowledge.vector.code-index/index-file!
  {:in        [:cat [:map
                     [:file-path [:string {:min 1}]]
                     [:ns-name [:maybe :string]]
                     [:form-names [:vector :string]]]]
   :out       vs/IndexResult
   :rel       (fn [_ out] (degraded? out))
   :num-tests 50})

(hst/deftrifecta-from-schema search-code-law
  hive-knowledge.vector.code-index/search-code
  {:in        [:cat :string [:? [:maybe [:int {:min 1 :max 20}]]]]
   :out       [:vector vs/CodeHit]
   :rel       (fn [_ out] (= [] out))
   :num-tests 50})

(hst/deftrifecta-from-schema stats-law
  hive-knowledge.vector.code-index/stats
  {:in        [:cat]
   :out       vs/IndexStats
   :rel       (fn [_ out] (and (= 384 (:dim out)) (= 100000 (:capacity out))))
   :num-tests 20})

(defn- temp-project
  "A temp dir holding two Clojure sources and one non-source file."
  []
  (let [d (str (Files/createTempDirectory "covk13-code-index" (make-array FileAttribute 0)))]
    (spit (str d "/a.clj") "(ns a.core)\n(defn f \"doc\" [x] x)\n(defn g [y] y)\n")
    (spit (str d "/b.clj") "(ns b.core)\n(def h 1)\n")
    (spit (str d "/notes.txt") "not a source")
    d))

(deftest-golden reindex-project-golden
  "test/golden/vector/code-index-reindex.edn"
  {:temp-project (ci/reindex-project! (temp-project))
   :missing-dir  (ci/reindex-project! "/nonexistent-covk13/src")
   :index-fn     (ci/index-function! {:fn-name "f" :ns-name "a.core" :arglists ["[x]"]})
   :index-file   (ci/index-file! {:file-path "/tmp/x.clj" :form-names ["f"]})})

(deftest ensure-index-is-idempotent-test
  (is (identical? (ci/ensure-index!) (ci/ensure-index!))))
