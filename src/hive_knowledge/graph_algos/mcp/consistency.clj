;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.mcp.consistency
  "MCP `kg consistency-list` and `kg consistency-check` handlers.

   `consistency-list` returns the latest emitted findings; assumes a
   prior `kg synth-run :name contradictions` has populated them.

   `consistency-check :id <id>` runs a single-node ad-hoc audit by
   testing whether the node sits inside any current cycle."
  (:require [hive-knowledge.graph-algos.synth.loop-consistency :as cons]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-knowledge.graph-algos.schema :as gs]))

(defn handle-consistency-list
  [_params]
  (r/ok {:findings (cons/current-findings)
         :count    (count (cons/current-findings))}))

(m/=> handle-consistency-list [:=> [:cat :any] gs/McpResult])

(defn handle-consistency-check
  [{:keys [id]}]
  (cond
    (nil? id) (r/err :missing-id)
    :else
    (let [hits (filter #(some #{id} (:members %)) (cons/current-findings))]
      (r/ok {:id id
             :in-cycles? (boolean (seq hits))
             :findings (vec hits)}))))

(m/=> handle-consistency-check [:=> [:cat [:map]] gs/McpResult])
