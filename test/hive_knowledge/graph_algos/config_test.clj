;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.config-test
  "[:kg-lifecycle :communities] selection: the config reader, and the
   :louvain backend dispatching on it through an injected reader (the
   backend record takes its reader as a field; no with-redefs)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.graph-algos.algo.louvain :as reference]
            [hive-knowledge.graph-algos.algo.louvain-csr :as csr]
            [hive-knowledge.graph-algos.backends :as backends]
            [hive-knowledge.graph-algos.config :as cfg]))

(deftest normalize-and-read
  (is (= {:louvain-kernel :csr} (cfg/normalize nil)))
  (is (= {:louvain-kernel :csr} (cfg/normalize {:louvain-kernel :gpu})))
  (is (= {:louvain-kernel :reference} (cfg/normalize {:louvain-kernel "reference"})))
  (let [asked (atom nil)]
    (is (= {:louvain-kernel :reference}
           (cfg/read-config (fn [p] (reset! asked p) {:louvain-kernel :reference}))))
    (is (= [:kg-lifecycle :communities] @asked)))
  (is (= cfg/defaults (cfg/read-config nil)))
  (is (= cfg/defaults (cfg/read-config (fn [_] (throw (ex-info "boom" {})))))))

(def ^:private edges
  [{:from "a" :to "b" :relation :refines} {:from "b" :to "c" :relation :refines}
   {:from "c" :to "a" :relation :refines} {:from "c" :to "d" :relation :relates}
   {:from "d" :to "e" :relation :refines} {:from "e" :to "f" :relation :refines}
   {:from "f" :to "d" :relation :refines}])

(defn- wf [rel] (get {:refines 1.0 :relates 0.1} rel))

(defn- backend-with [kernel]
  (backends/->LouvainBackend (constantly {:louvain-kernel kernel})))

(deftest louvain-backend-selects-the-configured-kernel
  (testing ":reference runs algo.louvain"
    (is (= (reference/detect-communities edges wf nil)
           (backends/-detect (backend-with :reference) edges wf nil))))
  (testing ":csr runs algo.louvain-csr"
    (is (= (csr/detect-communities edges wf nil)
           (backends/-detect (backend-with :csr) edges wf nil))))
  (testing "both name the same partition"
    (is (= (get-in (backends/-detect (backend-with :csr) edges wf nil) [:ok :labels])
           (get-in (backends/-detect (backend-with :reference) edges wf nil) [:ok :labels]))))
  (testing "registered keys"
    (is (every? backends/backend-keys [:louvain :louvain-csr :louvain-reference]))
    (is (= :louvain-reference (backends/-backend-name (backends/resolve-backend :louvain-reference))))))
