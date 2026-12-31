;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.surfacer
  "Triggered candidate-surfacer: the automated half of Hermeneutics.

   Runs ONLY on graph-mass triggers (not periodic — sometimes nothing has
   accumulated). Executes the read-only pipeline

     detect-scoped (Louvain seed)
       -> size gate
       -> structural cohesion filter
       -> naming gate (name or REJECT)

   and surfaces nameable candidates for human ratification.

   It NEVER persists synthetic L3 nodes (KG-write-guard axiom 20260429130205):
   surfacing is strictly read-only. The only side effect is handing the
   candidate report to a caller-supplied `shout-fn`; the shout transport
   itself lives in the MCP layer, kept out of this namespace so hive-knowledge
   never requires hive-mcp (addon-isolation)."
  (:require [hive-knowledge.graph.community :as community]
            [hive-knowledge.graph.naming :as naming]
            [hive-knowledge.graph.similarity :as sim]
            [hive-dsl.result :as r]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [malli.core :as m]))

(def ^:const trigger-thresholds
  "Graph-mass thresholds that fire a surfacing pass (Hermeneutics cadence)."
  {:new-l2 50 :new-axioms 5 :unnamed-clusters 3})

(defn triggered?
  "True when graph mass accumulated since the last pass clears ANY threshold."
  [{:keys [new-l2 new-axioms unnamed-clusters]
    :or {new-l2 0 new-axioms 0 unnamed-clusters 0}}]
  (or (>= new-l2 (:new-l2 trigger-thresholds))
      (>= new-axioms (:new-axioms trigger-thresholds))
      (>= unnamed-clusters (:unnamed-clusters trigger-thresholds))))

(m/=> triggered? [:=> [:cat [:map {:optional true} [:new-l2 {:optional true} :int] [:new-axioms {:optional true} :int] [:unnamed-clusters {:optional true} :int]]] :boolean])

(defn surface-scope
  "Read-only candidate pipeline for one scope. Never writes.

   opts:
     :existing-l3s  seq of existing L3 entry maps for naming dedup (e.g. CPPB,
                    Stratification). Defaults to [] (no dedup).
     :min-size :max-size :resolution :max-iter  forwarded to community stage.

   Returns Result<{:scope s
                   :seeded   <n communities in size band>
                   :candidates [naming-proposal ...]
                   :rejected   [{:members :scope :reason} ...]
                   :modularity <louvain Q>}>."
  [scope & [opts]]
  (if (str/blank? (str scope))
    (r/err :scope-required {:fn `surface-scope})
    (let [det (community/detect-scoped scope opts)]
      (if (r/err? det)
        det
        (let [{:keys [labels modularity]} (:ok det)
              comms        (community/labels->communities labels opts)
              sig-index    (sim/build-signature-index {:scope scope})
              existing-l3s (:existing-l3s opts [])
              graded       (for [{:keys [community members]} comms
                                 :let [core (community/cohesion-filter sig-index members opts)]]
                             (if (empty? core)
                               {:rejected {:community community
                                           :members (vec members)
                                           :scope scope
                                           :reason :no-cohesive-core}}
                               (let [cohesion (community/mean-cohesion sig-index core)
                                     cluster  {:members core :cohesion cohesion
                                               :scope scope :community community}
                                     named    (naming/name-candidate cluster existing-l3s)]
                                 (if (r/err? named)
                                   {:rejected {:community community
                                               :members (vec core)
                                               :scope scope
                                               :reason (:error named)}}
                                   {:candidate (:ok named)}))))]
          (log/info "surfacer/surface-scope"
                    {:scope scope :seeded (count comms)
                     :candidates (count (keep :candidate graded))})
          (r/ok {:scope scope
                 :seeded (count comms)
                 :candidates (vec (keep :candidate graded))
                 :rejected (vec (keep :rejected graded))
                 :modularity modularity}))))))

(m/=> surface-scope [:=> [:cat :any [:maybe :map]] [:or [:map [:ok :map]] [:map [:error :keyword]]]])

(defn surface!
  "Triggered entry point.

   If `metrics` does not clear a trigger, returns ok with :skipped and does
   nothing. Otherwise runs surface-scope and, when candidates exist and a
   `:shout-fn` is supplied, hands the report to it for human ratification.

   shout-fn is a 1-arg function receiving the ok report map; it is the ONLY
   side effect and is caller-supplied (keeps the shout transport in the MCP
   layer). No synthetic node is ever created here."
  [scope metrics & [{:keys [shout-fn] :as opts}]]
  (if-not (triggered? metrics)
    (r/ok {:scope scope :skipped :below-threshold :metrics metrics})
    (let [res (surface-scope scope (dissoc opts :shout-fn))]
      (when (and shout-fn (r/ok? res) (seq (:candidates (:ok res))))
        (shout-fn (:ok res)))
      res)))

(m/=> surface! [:=> [:cat :any :map [:maybe :map]] [:or [:map [:ok :map]] [:map [:error :keyword]]]])
