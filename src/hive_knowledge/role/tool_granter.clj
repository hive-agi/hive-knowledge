(ns hive-knowledge.role.tool-granter
  "ProfileToolGranter — the `IToolGranter` concretion for RoleCards.

   Turns a RoleCard `:role/tools` spec into the concrete allow/deny + sub-agent
   grant the spawn backends consume. The spec is one of:

     * a keyword            — a tool-profile PRESET key (e.g. :code-reviewer),
                              resolved to its union tool-name set,
     * {:allow [..] :deny [..]} — explicit allow/deny lists passed verbatim
                              (`:allow [\"*\"]` means \"all tools\"),
     * nil                  — no restriction (backend default / all tools).

   FAIL-LOUD `{:error :tools/unknown-preset}` on an unknown preset, per the
   `IToolGranter` contract.

   Loadable leaf: only the pure SPI leaves (`hive-contracts.role.ports` /
   `hive-contracts.role.card`) are required directly; the preset surface is reached
   via `requiring-resolve` at call time. A `preset-overrides` map (record field
   / constructor) injects an alternate preset surface for tests or other hosts.
   Wraps a `defrecord` so the impl is plain data — registrable and
   `satisfies?`-probed."
  (:require [hive-contracts.role.ports :as rp]
            [malli.core :as m]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn- resolve-presets-map
  "The effective preset catalog {preset-kw -> [profile-key ...]}.
   Uses `preset-overrides` :presets when injected (test double / hive-mcp-native
   surface), else lazily resolves `hive-agent.tools.profiles/presets`."
  [preset-overrides]
  (or (:presets preset-overrides)
      (deref (requiring-resolve 'hive-agent.tools.profiles/presets))))

(defn- resolve-preset->names
  "The effective `preset-key -> #{tool-name-string}` fn.
   Uses `preset-overrides` :preset-tool-names when injected, else lazily
   resolves `hive-agent.tools.profiles/preset-tool-names`."
  [preset-overrides]
  (or (:preset-tool-names preset-overrides)
      (requiring-resolve 'hive-agent.tools.profiles/preset-tool-names)))

(defrecord ProfileToolGranter [preset-overrides]
  rp/IToolGranter

  (grant [_ tool-spec]
    (cond
      ;; nil => no restriction; empty grant (backend defaults / all tools).
      (nil? tool-spec)
      {:tools [] :disallowed-tools [] :agents []}

      ;; keyword => tools-profile preset. FAIL-LOUD on an unknown preset.
      (keyword? tool-spec)
      (let [presets (resolve-presets-map preset-overrides)]
        (if (contains? presets tool-spec)
          {:tools            (vec (sort ((resolve-preset->names preset-overrides)
                                         tool-spec)))
           :disallowed-tools []
           :agents           []}
          (throw (ex-info (str "Unknown tool preset: " tool-spec)
                          {:error  :tools/unknown-preset
                           :preset tool-spec}))))

      ;; explicit {:allow :deny}; :allow ["*"] passes through verbatim.
      (map? tool-spec)
      {:tools            (vec (:allow tool-spec))
       :disallowed-tools (vec (:deny tool-spec))
       :agents           []}

      ;; anything else is a malformed spec — fail loud rather than silently coerce.
      :else
      (throw (ex-info (str "Unresolvable tool-spec: " (pr-str tool-spec))
                      {:error     :tools/invalid-spec
                       :tool-spec tool-spec}))))

  (known-presets [_]
    (set (keys (resolve-presets-map preset-overrides)))))

(defn make-profile-tool-granter
  "Construct a `ProfileToolGranter` (`IToolGranter`).

   With no arg the granter resolves presets from `hive-agent.tools.profiles`
   (the canonical PURE preset surface) at call time via `requiring-resolve`.

   Pass `preset-overrides` to swap the preset surface without touching the SPI
   leaf — useful for tests, or to run inside a standalone hive-mcp JVM where
   hive-agent is NOT on the classpath:
     {:presets           {preset-kw -> [profile-key ...]}   ; the catalog
      :preset-tool-names (fn [preset-kw] -> #{tool-name-string})}
   A nil/`{}` override falls back to the hive-agent surface."
  ([] (make-profile-tool-granter nil))
  ([preset-overrides]
   (->ProfileToolGranter preset-overrides)))

(m/=> make-profile-tool-granter [:function
                                  [:=> [:cat] [:fn #(satisfies? rp/IToolGranter %)]]
                                  [:=> [:cat [:maybe :map]] [:fn #(satisfies? rp/IToolGranter %)]]])
