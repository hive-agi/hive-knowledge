;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.role-addon
  "RoleAddon — IAddon for the RoleCards subsystem (addon-id \"hive.roles\").

   RoleCards bind, per step, {system-prompt, model, tools, memory-context} so
   each unit of work runs as a distinct persona on a job-appropriate model with
   a curated base+specific memory bundle and a job-scoped toolset. Built on the
   SPI ports in hive-contracts.role.ports; the concretions live under
   hive-knowledge.role.*.

   Lifecycle:
     initialize!       → register the :role memory type, construct the composed
                         subsystem {store router granter bundler composer} and
                         stash it for consumers.
     shutdown!         → drop the subsystem.
     tools             → [role tool] — author, inspect, preview and retire cards.
     hooks             → {:spawn/opts-overlay, :multi/verb, :multi/tool} —
                         spawn overlay and role DSL routing.
     schema-extensions → the `role` param on the agent tool.
     health            → reports whether the subsystem is live.

   Registered via the post-init hook pipeline in init.clj."
  (:require [hive-addon.protocol :as proto]
            [hive-knowledge.role.store :as store]
            [hive-knowledge.role.model-router :as router]
            [hive-knowledge.role.tool-granter :as granter]
            [hive-knowledge.role.memory-bundler :as bundler]
            [hive-knowledge.role.composer :as composer]
            [taoensso.timbre :as log]
            [hive-contracts.role.ports :as rp]
            [hive-dsl.result :as r]
            [hive-knowledge.role.tool :as role-tool]
            [hive-knowledge.host.memory-types :as memory-types]
            [hive-knowledge.host.role-addon :as role-host]
            [malli.core :as m]))

;;; ===========================================================================
;;; Role subsystem singleton (addon-managed)
;;; ---------------------------------------------------------------------------
;;; The composed ports — one live instance, accessible to Stage-A spawn wiring
;;; and the `role` tool. Built at initialize!, dropped at shutdown!.
;;; ===========================================================================

(defonce ^:private subsystem (atom nil))

(defn role-subsystem
  "Return the live role subsystem map
   {:store IRoleStore :router IModelRouter :granter IToolGranter
    :bundler IMemoryBundler :composer IRoleComposer}, or nil if not initialized."
  []
  @subsystem)

(defn role-composer
  "Convenience accessor for the live IRoleComposer (the value Stage-A wiring
   and the role tool consume), or nil."
  []
  (:composer @subsystem))

(defn spawn-overlay
  "hive.roles contribution to the generic :spawn/opts-overlay seam (registered
   via this addon's hooks). When the spawn request carries a :role, resolve the
   live RoleCard composer overlay and merge it into opts as GENERIC spawn keys
   the core/backends already understand: :model, :provider, :system-prompt,
   :allowed-tools, :disallowed-tools, and the role memory-context prepended to
   :task. Precedence: an explicit request :model overrides the card's model.
   No-op (opts unchanged) when there is no role, no live composer, or on any
   error — core never learns roles exist."
  [opts {:keys [request cwd project-id task kanban-task-id]}]
  (let [role-ref (:role request)]
    (if-not role-ref
      opts
      (or (r/rescue nil
            (when-let [composer (role-composer)]
              (let [step    (cond-> {}
                              (:model request)    (assoc :model (:model request))
                              (:provider request) (assoc :provider (:provider request)))
                    overlay (rp/compose composer role-ref step
                                        {:cwd cwd :project-id project-id
                                         :task task :kanban-task-id kanban-task-id})
                    bundle  (get-in overlay [:context-bundle :text])]
                (cond-> opts
                  (:model overlay)         (assoc :model (:model overlay))
                  (:provider overlay)      (assoc :provider (:provider overlay))
                  (:system-prompt overlay) (assoc :system-prompt (:system-prompt overlay))
                  (seq (:tools overlay))   (assoc :allowed-tools (:tools overlay))
                  (seq (:disallowed-tools overlay))
                  (assoc :disallowed-tools (:disallowed-tools overlay))
                  (and bundle (:task opts))
                  (assoc :task (str bundle "\n\n---\n\n" (:task opts)))))))
          opts))))

(defn- build-subsystem
  "Construct the four leaf concretions and fold them into a DefaultRoleComposer."
  []
  (let [store-i   (store/make-memory-role-store)
        router-i  (router/make-alias-model-router)
        granter-i (granter/make-profile-tool-granter)
        bundler-i (bundler/make-catchup-memory-bundler)
        composer-i (composer/default-role-composer
                    {:store   store-i
                     :router  router-i
                     :granter granter-i
                     :bundler bundler-i})]
    {:store   store-i
     :router  router-i
     :granter granter-i
     :bundler bundler-i
     :composer composer-i}))

;;; ===========================================================================
;;; :role memory type (M4)
;;; ---------------------------------------------------------------------------
;;; RoleCards persist as the :role memory type — queryable / KG-linked /
;;; supersedable. valid-type? is already permissive (auto-registers safe
;;; tokens), so this makes :role FIRST-CLASS: it appears in MCP type enums and
;;; carries deterministic catchup config (nil = not a catchup piggyback lane —
;;; we do not flood session catchup with every RoleCard).
;;; ===========================================================================

(def ^:private role-memory-type
  {:description "RoleCard: per-workflow-step binding of {system-prompt, model, tools, memory-context}."
   :abstraction 3
   :duration    :long
   :mcp?        true
   :catchup     nil})

(defn- register-role-type!
  "Register the :role memory type through the soft host seam; absent host is a no-op."
  []
  (memory-types/register! :role role-memory-type))

;;; ===========================================================================
;;; IAddon
;;; ===========================================================================

(defn make-addon
  "Create the RoleAddon IAddon instance (addon-id \"hive.roles\")."
  []
  (let [state (atom {:initialized? false})]
    (reify
      proto/IAddon

      (addon-id [_] "hive.roles")

      (addon-type [_] :native)

      (capabilities [_] #{:schema :health-reporting :tools})

      (initialize! [_ _config]
        (if (:initialized? @state)
          {:success? true :already-initialized? true}
          (try
            (register-role-type!)
            (reset! subsystem (build-subsystem))
            (reset! state {:initialized? true})
            (log/info "RoleAddon initialized (hive.roles): :role type registered, subsystem live")
            {:success? true :errors []}
            (catch Exception e
              (log/error "RoleAddon init failed:" (.getMessage e))
              {:success? false :errors [(.getMessage e)]}))))

      (shutdown! [_]
        (when (:initialized? @state)
          (reset! subsystem nil)
          (reset! state {:initialized? false})
          (log/info "RoleAddon shut down"))
        nil)

      (tools [_]
        ;; The role MCP tool covers read, preview, create, update, confirmed
        ;; upsert and confirmed retirement over the injected live subsystem.
        [(role-tool/tool-def {:subsystem role-subsystem})])

      (excluded-tools [_] #{})

      (schema-extensions [_]
        ;; Contribute the `role` spawn param to the core `agent` tool schema
        ;; (server.routes/make-tool merges these via ext/get-schema-extensions).
        ;; This is how the addon surfaces its param WITHOUT core naming roles.
        {"agent" {"role" {:type "string"
                          :description "[spawn] RoleCard id (e.g. 'reviewer') resolved via the hive.roles addon. Composes a per-ling overlay: routes the card's model/provider, applies its persona system-prompt, and prepends its base+specific memory-context to the task. Explicit 'model' overrides the card's. Fail-soft: unknown role or absent addon spawns with defaults."}}})

      (hooks [_]
        ;; Spawn overlay is registered through :spawn/opts-overlay.
        ;; Role commands use :multi/verb and the shared :multi/tool handler.
        {:spawn/opts-overlay spawn-overlay
         :multi/verb         role-tool/verbs
         :multi/tool         [{:tool-name "role"
                               :handler   (role-tool/handler role-subsystem)
                               :batchable nil}]})

      (health [_]
        (if (:initialized? @state)
          {:status :ok
           :details {:subsystem (boolean @subsystem)
                     :ports (when @subsystem (vec (keys @subsystem)))}}
          {:status :down
           :details {:reason "not initialized"}})))))

;;; ===========================================================================
;;; Registration (post-init hook entrypoint)
;;; ===========================================================================

(defonce ^:private addon-instance (atom nil))

(defn init-role-addon!
  "Post-init hook: register and initialize through the soft host seam. No-op
   until the host is available; retries work after a late host load."
  []
  (when (role-host/available?)
    (let [addon (make-addon)
          reg-result (role-host/register-addon! addon)]
      (if (:success? reg-result)
        (let [init-result (role-host/init-addon! "hive.roles")]
          (when (:success? init-result)
            (reset! addon-instance addon))
          (log/info "RoleAddon registered and initialized"
                    {:reg reg-result :init init-result}))
        (log/debug "RoleAddon registration skipped" {:result reg-result})))))

(defn get-addon-instance
  "Return the active RoleAddon instance, or nil."
  []
  @addon-instance)

;;; ===========================================================================
;;; Contracts
;;; ===========================================================================

(def ^:private Addon
  [:fn {:error/message "should satisfy hive-addon.protocol/IAddon"
        :gen/fmap (fn [_] (make-addon)) :gen/schema :nil}
   #(satisfies? proto/IAddon %)])

(def ^:private RoleComposer
  "The live IRoleComposer port value. Generated from the default concretion
   over empty in-memory leaves, so sampling never needs a running addon."
  [:fn {:error/message "should satisfy hive-contracts.role.ports/IRoleComposer"
        :gen/schema :nil
        :gen/fmap (fn [_] (composer/default-role-composer
                           {:store (store/make-memory-role-store)
                            :router (router/make-alias-model-router)}))}
   #(satisfies? rp/IRoleComposer %)])

(def SpawnOpts
  "Spawn opts map the :spawn/opts-overlay seam threads through overlays."
  [:map-of {:gen/schema [:map [:task {:optional true} :string]
                         [:model {:optional true} :string]]}
   :keyword :any])

(def SpawnCtx
  "Context handed to a :spawn/opts-overlay contributor."
  [:map
   [:request {:optional true} [:maybe [:map [:role {:optional true} :any]]]]
   [:cwd {:optional true} [:maybe :string]]
   [:project-id {:optional true} [:maybe :string]]
   [:task {:optional true} [:maybe :string]]
   [:kanban-task-id {:optional true} [:maybe :string]]])

(m/=> role-subsystem [:=> [:cat] [:maybe [:map [:store :any] [:router :any] [:granter :any]
                                         [:bundler :any] [:composer RoleComposer]]]])
(m/=> role-composer [:=> [:cat] [:maybe RoleComposer]])
(m/=> spawn-overlay [:=> [:cat SpawnOpts SpawnCtx] SpawnOpts])
(m/=> make-addon [:=> [:cat] Addon])
(m/=> init-role-addon! [:=> [:cat] :nil])
(m/=> get-addon-instance [:=> [:cat] [:maybe Addon]])