(ns hive-knowledge.host.memory-store
  "The host's memory-store registry, soft-resolved.

   hive-mcp owns the store registry and is not published to maven, so the
   lookup is resolved through the var at call time (hive-addon.host). With no
   host the lookup answers nil, which callers read as \"no store\"."
  (:require [hive-addon.host :as host]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(host/defsoft store-set? 'hive-mcp.protocols.memory/store-set?
  :absent (constantly false))

(host/defsoft get-store 'hive-mcp.protocols.memory/get-store
  :absent (constantly nil))

(defn available?
  "True when the host's memory-store registry is on the classpath right now."
  []
  (host/available? 'hive-mcp.protocols.memory/get-store))

(m/=> available? [:=> [:cat] :boolean])
