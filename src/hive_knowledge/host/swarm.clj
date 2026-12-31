(ns hive-knowledge.host.swarm
  "The host's coordination surface, soft-resolved: the delivery channel, the
   hivemind broadcast and ling readiness.

   All three are effects on a RUNNING host. With no host on the classpath there
   is no channel to subscribe to and no swarm to shout at, so subscribe!,
   unsubscribe! and shout! return (r/err :host/absent ..) rather than reporting
   a subscription or a broadcast that did not happen. wait-for-ling-ready
   answers nil, which reads as \"not ready\"."
  (:require [hive-addon.host :as host]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(host/defsoft subscribe! 'hive-mcp.channel.core/subscribe!)
(host/defsoft unsubscribe! 'hive-mcp.channel.core/unsubscribe!)
(host/defsoft context-get 'hive-mcp.channel.context-store/context-get
  :absent (constantly nil))

(host/defsoft shout! 'hive-mcp.hivemind.core/shout!)

(host/defsoft wait-for-ling-ready
  'hive-mcp.tools.consolidated.workflow.readiness/wait-for-ling-ready
  :absent (constantly nil))

(defn available?
  "True when the host's channel core is on the classpath right now."
  []
  (host/available? 'hive-mcp.channel.core/subscribe!))
