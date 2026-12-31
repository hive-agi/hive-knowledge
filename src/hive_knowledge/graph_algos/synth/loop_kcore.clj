;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.synth.loop-kcore
  "ISynthLoop: compute k-core decomposition, persist coreness per node.

   Downstream consumers:
   - catchup filter (GAV2-1.4) — surface only k-core(axioms) at session start
   - carto :detect/low-kcore-orphan detector — peripheral-node candidates"
  (:require [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.algo.kcore :as kcore]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-knowledge.graph-algos.synth.schema :as s]))

(def ^:const loop-name :kcore)

(def kcore-store
  "Authoritative in-process coreness map: {node-id k}."
  (atom {:coreness {} :degeneracy 0}))

(defn lookup
  "Return coreness for node, or 0 if unranked."
  [node-id]
  (get-in @kcore-store [:coreness node-id] 0))

(defn at-least
  "Nodes with coreness ≥ k."
  [k]
  (kcore/k-core-nodes (:coreness @kcore-store) k))

(defrecord KcoreLoop [reader weights writer]
  p/ISynthLoop
  (-loop-name [_] loop-name)
  (-run [_ snapshot _opts]
    (let [edges  (p/-edges reader snapshot)
          result (kcore/compute edges (partial p/-weight weights))]
      (if (r/err? result)
        result
        (let [{:keys [coreness degeneracy nodes]} (:ok result)]
          (reset! kcore-store {:coreness coreness :degeneracy degeneracy})
          (when writer
            (p/-batch-write writer
                            (mapv (fn [[id k]]
                                    {:id id :attr :synth/k-core :value (long k)})
                                  coreness)))
          (r/ok {:loop loop-name
                 :nodes nodes
                 :degeneracy degeneracy}))))))

(defn make-loop
  ([] (make-loop nil))
  ([writer]
   (->KcoreLoop (adapters/make-default-reader)
                (adapters/make-default-weights)
                writer)))

(m/=> lookup [:=> [:cat :any] nat-int?])
(m/=> at-least [:=> [:cat nat-int?] [:set :any]])
(m/=> make-loop [:function [:=> [:cat] s/SynthLoop] [:=> [:cat :any] s/SynthLoop]])
