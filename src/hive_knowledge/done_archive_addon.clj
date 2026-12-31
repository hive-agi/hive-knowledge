;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.done-archive-addon
  "DoneArchiveAddon — IAddon implementation for the done-archive subsystem.

   Manages the separate Datahike database for archived done-tasks.
   Registered via the addon pipeline in init.clj.

   Lifecycle:
     initialize! → opens Datahike connection, applies norms
     shutdown!   → closes Datahike connection
     tools       → [] (done-archive ops are extension functions, not MCP tools)
     health      → checks DB connectivity

   The done-archive DB is separate from the KG database:
     KG:           data/kg/datahike     (shared knowledge graph)
     Done-Archive: data/done-archive/datahike (completed task history)"
  (:require [hive-addon.protocol :as proto]
            [hive-knowledge.done-archive :as da]
            [taoensso.timbre :as log]
            [malli.core :as m]))

(defn make-addon
  "Create a DoneArchiveAddon IAddon instance.
   Implements the full IAddon protocol for the done-archive subsystem."
  []
  (let [state (atom {:initialized? false})]
    (reify
      proto/IAddon

      (addon-id [_] "hive.done-archive")

      (addon-type [_] :native)

      (capabilities [_] #{:schema :health-reporting})

      (initialize! [_ _config]
        (if (:initialized? @state)
          {:success? true :already-initialized? true}
          (try
            (da/ensure-conn!)
            (let [count (da/task-count)]
              (reset! state {:initialized? true
                             :task-count count})
              (log/info "DoneArchiveAddon initialized"
                        {:task-count count})
              {:success? true
               :errors []
               :metadata {:task-count count}})
            (catch Exception e
              (log/error "DoneArchiveAddon init failed:" (.getMessage e))
              {:success? false
               :errors [(.getMessage e)]}))))

      (shutdown! [_]
        (when (:initialized? @state)
          (da/close!)
          (reset! state {:initialized? false})
          (log/info "DoneArchiveAddon shut down"))
        nil)

      (tools [_]
        ;; Done-archive operations are registered as extension functions
        ;; via group-done-archive in init.clj, not as standalone MCP tools.
        ;; This keeps the tool namespace clean.
        [])

      (schema-extensions [_]
        ;; Done-archive has its own DB — no KG schema extensions needed.
        ;; Schema is managed via norms at hive_knowledge/norms/done-archive/.
        {})

      (health [_]
        (if (:initialized? @state)
          (if (da/healthy?)
            {:status :ok
             :details {:task-count (da/task-count)
                       :db-path "data/done-archive/datahike"}}
            {:status :degraded
             :details {:reason "DB connection unhealthy"}})
          {:status :down
           :details {:reason "not initialized"}}))

      (excluded-tools [_] #{})

      (hooks [_] {}))))

;; Tracks the active DoneArchiveAddon instance for health and shutdown.
(defonce ^:private addon-instance (atom nil))

(defn init-done-archive-addon!
  "Post-init hook: registers and initializes the DoneArchiveAddon.
   Called from init.clj's post-init hook pipeline.
   Zero-arg function — resolves addon-core fns at runtime to avoid
   circular compile-time dependencies.

   Idempotent: skips if already registered."
  []
  (let [register! (try (requiring-resolve 'hive-mcp.addons.core/register-addon!) (catch Exception _ nil))
        init!     (try (requiring-resolve 'hive-mcp.addons.core/init-addon!) (catch Exception _ nil))]
    (when (and register! init!)
      (let [addon (make-addon)
            reg-result (register! addon)]
        (if (:success? reg-result)
          (let [init-result (init! "hive.done-archive")]
            (when (:success? init-result)
              (reset! addon-instance addon))
            (log/info "DoneArchiveAddon registered and initialized"
                      {:reg reg-result :init init-result}))
          (log/debug "DoneArchiveAddon registration skipped"
                     {:result reg-result}))))))

(defn get-addon-instance
  "Return the active DoneArchiveAddon instance, or nil."
  []
  @addon-instance)

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private Addon
  [:fn {:error/message "should satisfy hive-addon.protocol/IAddon"
        :gen/fmap (fn [_] (make-addon)) :gen/schema :nil}
   #(satisfies? proto/IAddon %)])

(m/=> make-addon [:=> [:cat] Addon])
(m/=> init-done-archive-addon! [:=> [:cat] :nil])
(m/=> get-addon-instance [:=> [:cat] [:maybe Addon]])
