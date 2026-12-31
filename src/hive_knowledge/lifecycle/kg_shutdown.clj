;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.lifecycle.kg-shutdown
  "IShutdownHook for KG store close. Registered via hive-knowledge IAddon.init!.

   hive-mcp.knowledge-graph.connection owns the concrete close logic
   (close!). hive-knowledge only wraps + registers it
   as a lifecycle/IShutdownHook so orchestrated shutdown runs it in the
   correct priority band.

   Priority 320 sits in the 'store close' band (300-399): after client
   close (NATS/Chroma/Qdrant at 200-299), before final bookkeeping
   (session-end hooks / coordinator mark at 400+). See
   hive-mcp.protocols.lifecycle for the band guidance."
  (:require [taoensso.timbre :as log]
            [hive-dsl.resolve :refer [try-resolve]]
            [hive-knowledge.host.degrade :as degrade]
            [hive-spi.lifecycle.ports :as lifecycle]
            [hive-spi.lifecycle.registry :as reg]
            [malli.core :as m]))

;; =============================================================================
;; Close Resolution
;; =============================================================================
;;
;; hive-mcp.knowledge-graph.connection/close! closes the active store (and
;; flushes Datalevin's LMDB). Resolution happens at shutdown time, not at load
;; time. A host without it is a counted degradation: the stores stay open.

(defn- resolve-close-fn
  "Return the KG store close fn, or nil."
  []
  (try-resolve 'hive-mcp.knowledge-graph.connection/close!))

;; =============================================================================
;; KGStoreShutdown Record
;; =============================================================================

(defrecord KGStoreShutdown []
  lifecycle/IShutdownHook
  (shutdown-priority [_] 320)
  (shutdown-name     [_] "kg/stores")
  (shutdown!         [_ _ctx]
    (try
      (if-let [close-fn (resolve-close-fn)]
        (do (close-fn)
            (log/info "kg/stores shutdown hook: closed KG stores"))
        (degrade/record! :kg/store-close {:symbol 'hive-mcp.knowledge-graph.connection/close!}))
      (catch Throwable t
        ;; IShutdownHook contract: must not throw.
        (log/error t "kg/stores shutdown hook failed")))))

;; =============================================================================
;; Registration
;; =============================================================================

(defn install!
  "Register the KGStoreShutdown hook with hive-spi.lifecycle.registry.
   Idempotent — keyed by shutdown-name, so re-registration overwrites in
   place. Called from hive-knowledge.init during IAddon initialization."
  []
  (reg/register-shutdown! "kg/stores" (->KGStoreShutdown))
  :registered)

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> install! [:=> [:cat] [:= :registered]])
