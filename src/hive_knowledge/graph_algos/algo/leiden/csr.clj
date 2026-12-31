;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.leiden.csr
  "Leiden's view of the shared undirected CSR projection.

   The shape, the weight semantics and the array layout are defined by
   `hive-knowledge.graph-algos.adapters.csr`; this namespace only pins the
   options Leiden requires and wraps the build in a Result.

   Leiden pins :node-order :sorted — its local-move tie-breaks read dense
   ids, so the projection must not depend on edge-seq order."
  (:require [hive-knowledge.graph-algos.adapters.csr :as csr]
            [hive-dsl.result :as r]
            [hive-knowledge.graph-algos.schema :as gs]
            [malli.core :as m]))

(defn build
  "edges + weight-fn -> Result<CSR graph map>. Parallel edges summed,
   self-loops and non-positive weights dropped, each row ascending."
  [edges weight-fn]
  (r/rescue (r/err :leiden.csr/build-failed)
    (r/ok (csr/build-undirected edges weight-fn {:node-order :sorted}))))

(m/=> build [:=> [:cat gs/Arcs gs/WeightFn] (gs/ok-of gs/CsrUndirected)])
(m/=> labels->node-map [:function
                         [:=> [:cat gs/CsrBase gs/IntArray] gs/LabelMap]
                         [:=> [:cat gs/CsrBase gs/IntArray gs/WeightFn] gs/LabelMap]])

(defn labels->node-map "Translate a dense int label array back to {node-id label} using :idx->node." [& args] (apply csr/labels->node-map args))
