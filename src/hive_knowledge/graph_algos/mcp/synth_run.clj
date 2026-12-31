;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.mcp.synth-run
  "MCP `kg synth run` handler — manually trigger a synth loop.

   Inputs:
     :name - loop name (string or keyword); one of
             :communities | :gaps | :contradictions | :conductance
             | :hits | :kcore | :triangle | :betweenness
     :scope - optional scope filter

   Returns Result<{:loop ...}>.

   Manual dispatch. Periodic dispatch of the same loops lives in
   synth.scheduler, and both read their pinned options from synth.budget."
  (:require [hive-knowledge.graph-algos.synth.loop-communities :as comm]
            [hive-dsl.result :as r]
            [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.synth.loop-gaps :as gaps]
            [hive-knowledge.graph-algos.synth.loop-consistency :as cons]
            [hive-knowledge.graph-algos.synth.loop-conductance :as conduct]
            [hive-knowledge.graph-algos.synth.loop-hits :as lhits]
            [hive-knowledge.graph-algos.synth.loop-kcore :as lkcore]
            [hive-knowledge.graph-algos.synth.loop-triangle :as ltri]
            [hive-knowledge.graph-algos.synth.loop-betweenness :as lbtw]
            [hive-knowledge.graph-algos.synth.budget :as budget]
            [malli.core :as m]
            [hive-knowledge.graph-algos.schema :as gs]))

(def ^:private loop-fns
  {:communities    comm/make-loop
   :gaps           gaps/make-loop
   :contradictions cons/make-loop
   ;; GAV2-X.3 — conductance backfill loop. Scores synthetics' boundary
   ;; quality (lower phi = more cohesive). Downstream consumer: catchup
   ;; insights filter drops synthetics above a phi threshold.
   :conductance    conduct/make-loop
   :hits           lhits/make-loop
   :kcore          lkcore/make-loop
   :triangle       ltri/make-loop
   :betweenness    lbtw/make-loop})

(defn handle-synth-run
  "Run one synth loop by name. Options the SCHEDULE pins for that loop
   (synth.budget) apply here too, so a manual run and a scheduled run of
   the same loop do the same work; caller opts override them."
  [{:keys [name scope] :as opts}]
  (let [k (cond
            (keyword? name) name
            (string? name)  (keyword name)
            :else           nil)]
    (cond
      (nil? k)
      (r/err :missing-loop-name)

      :else
      (if-let [factory (get loop-fns k)]
        (let [loop     (factory)
              snapshot (when scope {:scope scope})
              pinned   (:opts (:ok (budget/entry k)))]
          (p/-run loop snapshot (merge pinned opts)))
        (r/err :unknown-loop {:name k})))))

(m/=> handle-synth-run [:=> [:cat [:map]] gs/McpResult])
