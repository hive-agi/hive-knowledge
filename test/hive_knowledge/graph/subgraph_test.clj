;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.subgraph-test
  "Facet for graph.subgraph. The namespace is an IO orchestrator over
   vector search + the host KG (no injectable ports), so the facets here
   pin the branches that are reachable without any host: the nil-query
   guard and the caught-exception error shape. :mutation false on the
   golden — the subjects are host-bound; there is no pure output schema
   to derive mutants from without a seeding stub."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-schemas.coverage :as cov]
            [hive-test.golden :refer [deftest-golden]]
            [hive-knowledge.graph.subgraph :as sg]))

(deftest extract-subgraph-requires-query
  (testing "a nil :query throws before any host call"
    (is (thrown? clojure.lang.ExceptionInfo (sg/extract-subgraph {:query nil})))))

;; Golden over the zero-seeds envelope: in the test JVM the vector-index
;; host returns no seeds for an unknown query, so extract-subgraph takes
;; its documented empty-result branch. This pins the public result shape.
;; (No mutation facet: the envelope is a fixed literal and the subject is
;; host-bound, so there is no schema to derive mutants from.)
(deftest-golden extract-subgraph-zero-seeds-envelope
  "test/golden/graph/subgraph-zero-seeds-envelope.edn"
  (let [out (sg/extract-subgraph {:query "zz-no-such-embedding-zz"})]
    {:error?   (boolean (:error out))
     :nodes    (:nodes out)
     :edges    (:edges out)
     :clusters (:clusters out)
     :stats    (:stats out)}))

(cov/deftest-contract-coverage subgraph-is-contracted
  {:paths  ["src/hive_knowledge/graph/subgraph.clj"]
   :exempt {}})
