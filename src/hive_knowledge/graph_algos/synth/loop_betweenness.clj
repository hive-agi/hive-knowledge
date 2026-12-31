;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.synth.loop-betweenness
  "ISynthLoop: compute Brandes betweenness, persist to :synth/betweenness
   via IKgWriter + in-process atom store.

   Atom store remains authoritative until IKgWriter wiring is verified
   end-to-end (mirrors loop_communities convention)."
  (:require [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.algo.betweenness :as bc]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-knowledge.graph-algos.synth.schema :as s]))

(def ^:const loop-name :betweenness)

(def betweenness-store
  "Authoritative in-process betweenness scores: {node-id score}."
  (atom {}))

(defn lookup
  "Return betweenness score for node, or 0.0 if unscored."
  [node-id]
  (get @betweenness-store node-id 0.0))

(defn top-n
  "Top-n nodes by betweenness desc. Returns [[id score] ...]."
  [n]
  (->> @betweenness-store
       (sort-by (comp - val))
       (take n)
       vec))

(defrecord BetweennessLoop [reader weights writer]
  p/ISynthLoop
  (-loop-name [_] loop-name)
  (-run [_ snapshot opts]
    (let [edges  (p/-edges reader snapshot)
          result (bc/compute edges
                             (partial p/-weight weights)
                             (select-keys opts [:normalize? :samples :seed]))]
      (if (r/err? result)
        result
        (let [{:keys [scores nodes samples exact?]} (:ok result)]
          (reset! betweenness-store scores)
          (when writer
            (p/-batch-write writer
                            (mapv (fn [[id s]]
                                    {:id id :attr :synth/betweenness :value (double s)})
                                  scores)))
          (r/ok {:loop    loop-name
                 :nodes   nodes
                 :samples samples
                 :exact?  exact?
                 :max     (when (seq scores) (apply max (vals scores)))}))))))

(defn make-loop
  ([] (make-loop nil))
  ([writer]
   (->BetweennessLoop (adapters/make-default-reader)
                      (adapters/make-default-weights)
                      writer)))

(m/=> lookup [:=> [:cat :any] number?])
(m/=> top-n [:=> [:cat nat-int?] s/Ranked])
(m/=> make-loop [:function [:=> [:cat] s/SynthLoop] [:=> [:cat :any] s/SynthLoop]])
