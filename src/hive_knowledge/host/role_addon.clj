(ns hive-knowledge.host.role-addon
  "Host addon registration, soft-resolved so the role addon loads without hive-mcp."
  (:require [hive-addon.host :as host]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(host/defsoft register-addon! 'hive-mcp.addons.core/register-addon!
  :absent (constantly nil))
(host/defsoft init-addon! 'hive-mcp.addons.core/init-addon!
  :absent (constantly nil))

(defn available? []
  (and (host/available? 'hive-mcp.addons.core/register-addon!)
       (host/available? 'hive-mcp.addons.core/init-addon!)))
