;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.synth.loop-triangle
  "ISynthLoop: triangle counts + local clustering coefficient.

   Persists :synth/triangle-count and :synth/clustering-coef per node."
  (:require [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.algo.triangle :as tri]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-knowledge.graph-algos.synth.schema :as s]))

(def ^:const loop-name :triangle)

(def triangle-store
  "Authoritative: {:triangles {id long} :clustering-coef {id double}
                   :avg-coef double :global-triangles long}."
  (atom {:triangles {} :clustering-coef {} :avg-coef 0.0 :global-triangles 0}))

(defn coef
  [node-id]
  (get-in @triangle-store [:clustering-coef node-id] 0.0))

(defn triangle-count
  [node-id]
  (get-in @triangle-store [:triangles node-id] 0))

(defrecord TriangleLoop [reader weights writer]
  p/ISynthLoop
  (-loop-name [_] loop-name)
  (-run [_ snapshot _opts]
    (let [edges  (p/-edges reader snapshot)
          result (tri/compute edges (partial p/-weight weights))]
      (if (r/err? result)
        result
        (let [{:keys [triangles clustering-coef avg-coef
                      global-triangles nodes]} (:ok result)]
          (reset! triangle-store {:triangles triangles
                                  :clustering-coef clustering-coef
                                  :avg-coef avg-coef
                                  :global-triangles global-triangles})
          (when writer
            (p/-batch-write
             writer
             (into []
                   (mapcat (fn [[id t]]
                             [{:id id :attr :synth/triangle-count  :value (long t)}
                              {:id id :attr :synth/clustering-coef :value (double (get clustering-coef id 0.0))}]))
                   triangles)))
          (r/ok {:loop loop-name
                 :nodes nodes
                 :avg-coef avg-coef
                 :global-triangles global-triangles}))))))

(defn make-loop
  ([] (make-loop nil))
  ([writer]
   (->TriangleLoop (adapters/make-default-reader)
                   (adapters/make-default-weights)
                   writer)))

(m/=> coef [:=> [:cat :any] number?])
(m/=> triangle-count [:=> [:cat :any] nat-int?])
(m/=> make-loop [:function [:=> [:cat] s/SynthLoop] [:=> [:cat :any] s/SynthLoop]])
