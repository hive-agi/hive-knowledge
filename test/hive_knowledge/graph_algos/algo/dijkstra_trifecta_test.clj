;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.dijkstra-trifecta-test
  "Trifecta contract for weighted shortest-path behavior.

   Facets:
   - golden: stable representative paths and errors
   - property: subject is total over known valid graph cases
   - mutation: broken path/cost/error implementations are caught"
  (:require [clojure.test :refer [is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-knowledge.graph-algos.algo.dijkstra :as dijk]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-knowledge.graph-algos.protocols :as p]))

(def ^:private weights
  (adapters/make-default-weights))

(defn- weight-of
  [rel]
  (p/-weight weights rel))

(def ^:private line
  [{:from "A" :to "B" :relation :refines :confidence 1.0}
   {:from "B" :to "C" :relation :refines :confidence 1.0}
   {:from "C" :to "D" :relation :refines :confidence 1.0}])

(def ^:private diamond
  [{:from "A" :to "B" :relation :refines :confidence 1.0}
   {:from "A" :to "C" :relation :depends-on :confidence 1.0}
   {:from "B" :to "D" :relation :refines :confidence 1.0}
   {:from "C" :to "D" :relation :depends-on :confidence 1.0}])

(def ^:private cut-graph
  [{:from "A" :to "B" :relation :refines :confidence 1.0}
   {:from "B" :to "C" :relation :supersedes :confidence 1.0}
   {:from "A" :to "C" :relation :depends-on :confidence 1.0}])

(def ^:private cases
  {:self       {:edges line :from "A" :to "A"}
   :direct     {:edges line :from "A" :to "B"}
   :multi-hop  {:edges line :from "A" :to "D"}
   :preferred  {:edges diamond :from "A" :to "D"}
   :cut-around {:edges cut-graph :from "A" :to "C"}
   :no-path    {:edges [{:from "A" :to "B" :relation :refines :confidence 1.0}]
                :from "A" :to "Z"}})

(defn run-shortest-path-contract
  [{:keys [edges from to]}]
  (let [{:keys [ok error]} (dijk/shortest-path edges from to weight-of)]
    (if ok
      {:status :ok
       :path   (:path ok)
       :cost   (:cost ok)}
      {:status :error
       :error  error})))

(defn- contract-shape-ok?
  [out]
  (case (:status out)
    :ok    (and (vector? (:path out))
                (number? (:cost out)))
    :error (keyword? (:error out))
    false))

(def ^:private gen-case
  (gen/elements (vals cases)))

(defn- assert-contract-cases
  []
  (is (= {:status :ok :path [] :cost 0.0}
         (run-shortest-path-contract (:self cases))))
  (is (= {:status :ok :path [["A" :refines "B"]] :cost 1.0}
         (run-shortest-path-contract (:direct cases))))
  (is (= {:status :ok
          :path   [["A" :refines "B"]
                   ["B" :refines "C"]
                   ["C" :refines "D"]]
          :cost   3.0}
         (run-shortest-path-contract (:multi-hop cases))))
  (is (= :refines
         (second (first (:path (run-shortest-path-contract (:preferred cases)))))))
  (is (not (some #{:supersedes}
                 (map second (:path (run-shortest-path-contract (:cut-around cases)))))))
  (is (= {:status :error :error :no-path}
         (run-shortest-path-contract (:no-path cases)))))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta dijkstra-shortest-path-contract
  hive-knowledge.graph-algos.algo.dijkstra-trifecta-test/run-shortest-path-contract
  {:golden-path "test/golden/graph-algos/dijkstra-shortest-path.edn"
   :cases       cases
   :gen         gen-case
   :pred        contract-shape-ok?
   :property-type :pred
   :num-tests   100
   :mutations
   [["always-error" (fn [_] {:status :error :error :no-path})]
    ["drop-path"    (fn [input]
                      (dissoc (run-shortest-path-contract input) :path))]
    ["zero-cost"    (fn [input]
                      (let [out (run-shortest-path-contract input)]
                        (cond-> out
                          (= :ok (:status out)) (assoc :cost 0.0))))]]
   :assert assert-contract-cases})
