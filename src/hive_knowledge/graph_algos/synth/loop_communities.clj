;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.synth.loop-communities
  "ISynthLoop impl: detect communities and persist labels.

   Persistence (initial):
   - In-process atom `community-store` keyed by node-id → community.
   - When IKgWriter is wired, this loop also calls -write-attr to
     persist :community/id back into the KG; for now the atom is
     authoritative and `kg cluster :id` reads from it.

   Idempotent: running twice on the same snapshot yields the same labels
   (Louvain is deterministic given sorted node order)."
  (:require [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.backends :as backends]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-knowledge.graph-algos.synth.schema :as s]))

(def ^:const loop-name :communities)

(def community-store
  "Authoritative in-process community labels: {node-id community-id}."
  (atom {}))

(defn lookup
  "Look up community for a node id. Returns label or nil."
  [node-id]
  (get @community-store node-id))

(defn members
  "Return all node-ids in a given community."
  [community-id]
  (->> @community-store
       (filter (fn [[_ c]] (= c community-id)))
       (map first)
       vec))

(defn list-communities
  "Return [{:community id :size n} ...] sorted by size desc."
  []
  (->> @community-store
       (group-by val)
       (map (fn [[c xs]] {:community c :size (count xs)}))
       (sort-by (comp - :size))
       vec))

(defrecord CommunitiesLoop [reader weights writer]
  p/ISynthLoop
  (-loop-name [_] loop-name)
  (-run [_ snapshot opts]
    (let [edges  (p/-edges reader snapshot)
          result (backends/detect-louvain edges
                                          (partial p/-weight weights)
                                          (select-keys opts [:resolution :max-iter]))]
      (if (r/err? result)
        result
        (let [{:keys [labels modularity communities iters]} (:ok result)]
          (reset! community-store labels)
          (when writer
            (doseq [[id c] labels]
              (p/-write-attr writer id :community/id c)))
          (r/ok {:loop loop-name
                 :modularity modularity
                 :communities communities
                 :iters iters
                 :node-count (count labels)}))))))

(defn make-loop
  ([] (make-loop nil))
  ([writer]
   (->CommunitiesLoop (adapters/make-default-reader)
                      (adapters/make-default-weights)
                      writer)))

(m/=> members [:=> [:cat :any] [:vector s/NodeId]])
(m/=> list-communities [:=> [:cat] [:vector [:map [:community :any] [:size pos-int?]]]])
(m/=> make-loop [:function [:=> [:cat] s/SynthLoop] [:=> [:cat :any] s/SynthLoop]])
