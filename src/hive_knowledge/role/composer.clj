(ns hive-knowledge.role.composer
  "DefaultRoleComposer — the IRoleComposer that folds the four leaf RoleCard
   ports (IRoleStore, IModelRouter, IToolGranter, IMemoryBundler) into a single
   spawn-opts OVERLAY.

   Depends ONLY on the SPI port contracts (hive-contracts.role.ports) — the concrete
   leaf impls are injected, so this namespace stays decoupled from how each port
   is backed.

   Precedence: per-step overrides on `step` (:model / :role / :tools / :memory /
   :system-prompt) WIN over the RoleCard's own fields. A nil/missing role with
   no step overrides yields {} (a missing role is NOT an error, per the
   IRoleComposer contract)."
  (:require [hive-contracts.role.ports :as rp]
            [hive-contracts.role.card :as card]
            [malli.core :as m]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn- nil-or-empty?
  "True when x is nil or an empty seqable. Guards additive overlay assoc."
  [x]
  (or (nil? x) (and (coll? x) (empty? x))))

(defn normalize-role-ref
  "Normalize MCP role ids to the namespaced RoleCard id convention.
   Bare strings such as \"reviewer\" become :role/reviewer; a string already
   prefixed with role/ resolves to the same id. Inline cards and keywords
   pass through for the store's usual validation/miss semantics."
  [role-ref]
  (if (string? role-ref)
    (let [id (if (.startsWith ^String role-ref "role/")
               (subs role-ref 5)
               role-ref)]
      (when (and (seq id) (= id (.trim ^String id))
                 (not (.contains ^String id "/")))
        (keyword "role" id)))
    role-ref))

(m/=> normalize-role-ref [:=> [:cat :any] :any])

(defn- resolve-card
  "Resolve the effective RoleCard, honoring a per-step :role override.
   Returns a conformant RoleCard map, or nil when no role applies."
  [store role-ref step]
  (let [effective (normalize-role-ref (or (:role step) role-ref))]
    (cond
      (nil? effective) nil
      ;; inline card map passed directly
      (map? effective) (when (card/valid? effective) effective)
      ;; keyword id -> store lookup (nil on miss, per IRoleStore contract)
      :else            (rp/get-role store effective))))

(defrecord DefaultRoleComposer [store router granter bundler]
  rp/IRoleComposer
  (compose [_ role-ref step ctx]
    (let [card*        (resolve-card store role-ref step)
          ;; per-step overrides win over the card's own fields
          model-ref    (or (:model step) (:role/model card*) :inherit)
          tool-spec    (or (:tools step) (:role/tools card*))
          selector     (or (:memory step) (:role/memory card*))
          sys-prompt   (or (:system-prompt step) (:role/system-prompt card*))]
      ;; Short-circuit: nothing to overlay.
      (if (and (nil? card*)
               (= :inherit model-ref)
               (nil? tool-spec)
               (nil? selector)
               (nil? sys-prompt))
        {}
        (let [resolved (rp/resolve-model router model-ref)        ; nil for :inherit
              tier     (rp/model-tier router model-ref)           ; nil for :inherit
              grant    (when (some? tool-spec) (rp/grant granter tool-spec))
              bundle   (when (some? selector) (rp/assemble bundler selector ctx))]
          (cond-> {}
            (:model resolved)               (assoc :model (:model resolved)
                                                   :provider (:provider resolved))
            (some? sys-prompt)              (assoc :system-prompt sys-prompt)
            (not (nil-or-empty? (:tools grant)))
            (assoc :tools (:tools grant))
            (not (nil-or-empty? (:disallowed-tools grant)))
            (assoc :disallowed-tools (:disallowed-tools grant))
            (not (nil-or-empty? (:agents grant)))
            (assoc :agents (:agents grant))
            (some? bundle)                  (assoc :context-bundle bundle)
            (:role/id card*)               (assoc :role/id (:role/id card*))
            (some? tier)                    (assoc :role/tier tier)))))))

(defn default-role-composer
  "Construct a DefaultRoleComposer from its four injected port impls.
   Arguments: {:store IRoleStore :router IModelRouter
               :granter IToolGranter :bundler IMemoryBundler}."
  [{:keys [store router granter bundler]}]
  (->DefaultRoleComposer store router granter bundler))

(m/=> default-role-composer [:=> [:cat [:map
                                       [:store [:fn #(satisfies? rp/IRoleStore %)]]
                                       [:router [:fn #(satisfies? rp/IModelRouter %)]]
                                       [:granter [:fn #(satisfies? rp/IToolGranter %)]]
                                       [:bundler [:fn #(satisfies? rp/IMemoryBundler %)]]]]
                             [:fn #(satisfies? rp/IRoleComposer %)]])
