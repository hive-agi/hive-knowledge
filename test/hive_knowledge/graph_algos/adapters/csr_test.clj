;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.adapters.csr-test
  "CSR projections over their m/=> contracts: arc drops, merge ops and
   node-map translations behave on hand-picked and generated graphs."
  (:require [clojure.test :refer [deftest is]]
            [hive-knowledge.graph-algos.adapters.csr :as csr]
            [hive-knowledge.graph-algos.schema :as gs]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]
            [malli.core :as m]))

(def ^:private wf
  (let [w {:refines 1.0 :depends-on 0.8}]
    (fn [rel] (get w rel 0.3))))

(def ^:private triangle
  [{:from "A" :to "B" :relation :refines :confidence 1.0}
   {:from "B" :to "C" :relation :refines :confidence 1.0}
   {:from "A" :to "C" :relation :depends-on :confidence 1.0}])

(hst/deftrifecta-from-schema build-undirected-law
  hive-knowledge.graph-algos.adapters.csr/build-undirected
  {:in  [:cat gs/Arcs gs/WeightFn]
   :out gs/CsrUndirected
   ;; n counts the distinct endpoints of kept arcs; kept = non-nil endpoints,
   ;; not a self-loop (self-loops are dropped by the projection, measured on
   ;; [{:from "b" :to "b"}] -> n = 0) and positive weight.
   :rel (fn [[arcs wf] out]
          (let [kept  (filter (fn [{:keys [from to relation]}]
                                (and from to (not= from to)
                                     (pos? (double (wf relation)))))
                              arcs)
                nodes (into #{} (mapcat (juxt :from :to)) kept)]
            (and (= (count nodes) (:n out))
                 (= (inc (count nodes)) (alength ^ints (:xadj out))))))
   :num-tests 50})

(deftest-golden csr-projection-golden
  "test/golden/graph_algos/adapters/csr-projection.edn"
  (let [u (csr/build-undirected triangle wf)
        d (csr/build-directed triangle wf)]
    {:n            (:n u)
     :idx->node    (:idx->node u)
     :xadj         (vec (:xadj u))
     :adjncy       (vec (:adjncy u))
     :degree       (vec (:degree u))
     :two-m        (:two-m u)
     :out-xadj     (vec (:out-xadj d))
     :out-adj      (vec (:out-adj d))
     :labels       (csr/labels->node-map u (int-array [0 0 1]))
     :scores       (csr/scores->node-map u (double-array [1.0 2.0 3.0]))
     :counts       (csr/counts->node-map u (int-array [1 2 3]))}))

(deftest arc-drop-rules
  (is (= 0 (:n (csr/build-undirected [{:from nil :to "B" :relation :refines}
                                      {:from "A" :to "A" :relation :refines}
                                      {:from "A" :to "B" :relation :unknown-cut :confidence 0.0}]
                                     wf))))
  (is (m/validate gs/CsrUndirected (csr/build-undirected [] wf)))
  (is (m/validate gs/CsrDirected (csr/build-directed [] wf))))
