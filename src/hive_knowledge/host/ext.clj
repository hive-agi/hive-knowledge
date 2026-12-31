(ns hive-knowledge.host.ext
  "The host's extension registry, soft-resolved.

   hive-mcp is the HOST and is not published to maven, so a load-time
   `(:require [hive-mcp.extensions.registry ...])` makes the requiring
   namespace unloadable wherever the host is absent. The registry surface this
   addon uses is small and is declared once here, resolved through the var at
   call time (hive-addon.host).

   Registration is a side effect on the host's registry: with no host there is
   nothing to register into, so `register!` and `register-many!` return
   (r/err :host/absent ..) and the caller decides whether that is fatal.
   `get-extension` is a lookup and answers nil, which every call site already
   handles as \"no extension\"."
  (:require [hive-addon.host :as host]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(host/defsoft register! 'hive-mcp.extensions.registry/register!)
(host/defsoft register-many! 'hive-mcp.extensions.registry/register-many!)
(host/defsoft deregister! 'hive-mcp.extensions.registry/deregister!)
(host/defsoft get-extension 'hive-mcp.extensions.registry/get-extension
  :absent (constantly nil))

(defn available?
  "True when the host's extension registry is on the classpath right now."
  []
  (host/available? 'hive-mcp.extensions.registry/register!))
