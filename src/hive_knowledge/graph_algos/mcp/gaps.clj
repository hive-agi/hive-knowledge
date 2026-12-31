;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.mcp.gaps
  "MCP `kg gaps list` handler — list current open pointer-gap findings."
  (:require [hive-knowledge.graph-algos.synth.loop-gaps :as gaps]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-knowledge.graph-algos.schema :as gs]))

(defn handle-gaps-list
  [_params]
  (r/ok {:gaps (gaps/current-gaps)
         :count (count (gaps/current-gaps))}))

(m/=> handle-gaps-list [:=> [:cat :any] gs/McpResult])
