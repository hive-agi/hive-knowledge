(ns hive-knowledge.role.model-router
  "AliasModelRouter — the `IModelRouter` concretion for RoleCards.

   Resolves a RoleCard `:role/model` reference (capability ALIAS keyword,
   raw model-id string, or `:inherit`) to a concrete provider+model (IDENTITY)
   and a cost tier (one of #{:free :economy :standard :premium}).

   The alias vocabulary is `hive-contracts.role.card/default-model-aliases`, composed
   with an optional per-instance `alias-overrides` map (overrides win).

   Loadable leaf: only the pure SPI leaves (`hive-contracts.role.ports` /
   `hive-contracts.role.card`) are required directly. Wraps a `defrecord` so the impl
   is plain data — registrable and `satisfies?`-probed, swappable in tests."
  (:require [hive-contracts.role.card :as card]
            [hive-contracts.role.ports :as rp]
            [malli.core :as m]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn- merged-aliases
  "The effective IDENTITY map: `card/default-model-aliases` with the
   per-instance overrides merged on top (overrides win)."
  [alias-overrides]
  (merge card/default-model-aliases alias-overrides))

(defn- expand-ref
  "Expand a model-ref to a concrete id string using `aliases`.
   A string passes through unchanged; `:inherit` and unknown keywords
   yield nil. Never throws — policy for nil belongs to the caller."
  [aliases model-ref]
  (cond
    (string? model-ref)    model-ref
    (= :inherit model-ref) nil
    (keyword? model-ref)   (get aliases model-ref)
    :else                  nil))

(defrecord AliasModelRouter [alias-overrides]
  rp/IModelRouter

  (resolve-model [_ model-ref]
    ;; :inherit => do NOT override the spawn default.
    (when-not (= :inherit model-ref)
      (let [aliases (merged-aliases alias-overrides)
            id      (cond
                      (string? model-ref) model-ref
                      (keyword? model-ref)
                      (or (get aliases model-ref)
                          ;; Unknown keyword alias is FAIL-LOUD per contract.
                          (throw (ex-info (str "Unknown model alias: " model-ref)
                                          {:error :model/unknown-alias
                                           :ref   model-ref})))
                      :else
                      (throw (ex-info (str "Unresolvable model ref: " (pr-str model-ref))
                                      {:error :model/unknown-alias
                                       :ref   model-ref})))
            resolved ((requiring-resolve
                       'hive-mcp.agent.openrouter/resolve-provider-model)
                      {:model id})]
        ;; Pin the contract shape regardless of upstream extra keys.
        (select-keys resolved [:provider :model]))))

  (model-tier [_ model-ref]
    ;; :inherit => no tier. Otherwise expand (string passthrough) then
    ;; classify; classify-model-tier never throws (nil id -> :standard).
    (when-not (= :inherit model-ref)
      ((requiring-resolve 'hive-mcp.agent.budget-router/classify-model-tier)
       (expand-ref (merged-aliases alias-overrides) model-ref))))

  (known-aliases [_]
    (set (keys (merged-aliases alias-overrides)))))

(defn make-alias-model-router
  "Construct an `AliasModelRouter` (`IModelRouter`).

   With no arg the router uses `hive-contracts.role.card/default-model-aliases`
   verbatim. Pass an `alias-overrides` map (alias-kw -> concrete model-id
   string) to retarget/extend the vocabulary from config; overrides merge
   over the defaults (override wins). A nil override is treated as `{}`."
  ([] (make-alias-model-router {}))
  ([alias-overrides]
   (->AliasModelRouter (or alias-overrides {}))))

(m/=> make-alias-model-router [:function
                                [:=> [:cat] [:fn #(satisfies? rp/IModelRouter %)]]
                                [:=> [:cat [:maybe [:map-of :keyword :string]]] [:fn #(satisfies? rp/IModelRouter %)]]])
