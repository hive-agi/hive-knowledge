;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.synth.loop-consistency
  "ISynthLoop: detect contradicts / supersedes cycles via Tarjan SCC.

   Cycle in :supersedes  = stale anchor (something supersedes itself).
   Cycle in :contradicts = unresolved conflict.

   Each cycle becomes a high-severity Finding emitted via the supplied
   shouter callback."
  (:require [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.algo.tarjan :as tarjan]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-dsl.result :as r]
            [taoensso.timbre :as log]
            [malli.core :as m]
            [hive-knowledge.graph-algos.synth.schema :as s]))

(def ^:const loop-name :contradictions)

(def ^:const watched-relations #{:supersedes :contradicts})

(def ^:private findings-store
  (atom []))

(defn current-findings
  []
  @findings-store)

(defn- norm-relation
  [rel]
  (cond (keyword? rel) rel
        (string? rel)  (keyword rel)
        :else          (keyword (str rel))))

(defn- filter-by-relation
  [edges rel-set]
  (filter (fn [{:keys [relation]}]
            (contains? rel-set (norm-relation relation)))
          edges))

(defn- shout
  [shouter finding]
  (when shouter
    (try (shouter finding)
         (catch Exception e
           (log/warn "consistency shout failed:" (.getMessage e))))))

(defrecord ConsistencyLoop [reader shouter]
  p/ISynthLoop
  (-loop-name [_] loop-name)
  (-run [_ snapshot _opts]
    (let [edges    (p/-edges reader snapshot)
          findings
          (into []
                (mapcat
                 (fn [rel]
                   (let [filtered (filter-by-relation edges #{rel})
                         r        (tarjan/cycles-among filtered)]
                     (when (r/ok? r)
                       (mapv (fn [scc]
                               {:event :consistency-cycle
                                :priority :high
                                :relation rel
                                :members (vec (sort scc))
                                :size (count scc)})
                             (:cycles (:ok r)))))))
                watched-relations)]
      (reset! findings-store findings)
      (doseq [f findings] (shout shouter f))
      (r/ok {:loop loop-name
             :findings-count (count findings)
             :findings findings}))))

(defn make-loop
  ([] (make-loop nil))
  ([shouter]
   (->ConsistencyLoop (adapters/make-default-reader) shouter)))

(def Finding
  "One cycle among :supersedes or :contradicts edges."
  [:map [:event [:= :consistency-cycle]] [:priority [:= :high]]
   [:relation [:enum :supersedes :contradicts]] [:members [:vector :any]] [:size pos-int?]])

(m/=> current-findings [:=> [:cat] [:vector Finding]])
(m/=> make-loop [:function [:=> [:cat] s/SynthLoop] [:=> [:cat [:maybe ifn?]] s/SynthLoop]])
