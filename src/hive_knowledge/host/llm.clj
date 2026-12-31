(ns hive-knowledge.host.llm
  "The host's model-call and config surface, soft-resolved.

   `chat` is the LLMBackend protocol fn and `get-in-config` the host's config
   reader. Both are declared once here so the host-symbols suite checks they
   still resolve; with no host on the classpath `chat` answers
   (r/err :host/absent ..), which no caller mistakes for a :text reply, and
   `get-in-config` answers nil, which every caller reads as \"unset\"."
  (:require [hive-addon.host :as host]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(host/defsoft chat 'hive-mcp.agent.protocol/chat)

(host/defsoft get-in-config 'hive-mcp.config.core/get-in-config
  :absent (constantly nil))
