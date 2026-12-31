(ns hive-knowledge.dsl.multi-hooks
  "`:multi/*` IAddon hook entries owned by `hive.knowledge`.

   Routed by hive-mcp `addons/core.clj` namespace dispatch into
   `hive-mcp.multi.registry` under owner `\"hive.knowledge\"`. Adds compact
   verb codes for kg navigation, enrich, and codebase-map (carto), plus the
   param aliases those verbs need.

   Decision: 20260429230453-7e7627cc."
  (:require [hive-spi.schema.registry :as reg]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def kg-verbs
  "kg navigation — extends core's k> k^ k! k# with semantic + structural cmds."
  [{:code "ko" :tool "kg" :command "outline"}
   {:code "kf" :tool "kg" :command "focus"}
   {:code "kx" :tool "kg" :command "expand"}
   {:code "ke" :tool "kg" :command "explore"}
   {:code "kn" :tool "kg" :command "neighborhood"}
   {:code "kr" :tool "kg" :command "relate"}
   {:code "kO" :tool "kg" :command "orient"}
   {:code "kF" :tool "kg" :command "frontier"}
   {:code "kd" :tool "kg" :command "deep-explore"}
   {:code "ks" :tool "kg" :command "summarize"}
   {:code "kc" :tool "kg" :command "context"}
   {:code "kp" :tool "kg" :command "path"}])

(def enrich-verbs
  "enrich — catchup-side enrichment + per-task context."
  [{:code "e+" :tool "enrich" :command "enrich"}
   {:code "ec" :tool "enrich" :command "context-for-task"}])

(def carto-verbs
  "carto — z-family (`c` is taken by config)."
  [{:code "z/" :tool "carto" :command "scan"}
   {:code "z?" :tool "carto" :command "status"}
   {:code "z>" :tool "carto" :command "sync"}
   {:code "z@" :tool "carto" :command "ns"}
   {:code "z!" :tool "carto" :command "impact"}
   {:code "zd" :tool "carto" :command "carto_definition"}
   {:code "zc" :tool "carto" :command "carto_callers"}
   {:code "zC" :tool "carto" :command "carto_callees"}
   {:code "zr" :tool "carto" :command "recipe"}
   {:code "z*" :tool "carto" :command "structural-search"}
   {:code "z~" :tool "carto" :command "semantic-grep"}])

(def param-aliases
  "Single-char shortcuts shared across the kg/enrich/carto verb families."
  [{:short "r" :full :relation}
   {:short "l" :full :limit}
   {:short "o" :full :offset}
   {:short "F" :full :from}
   {:short "T" :full :to}
   {:short "s" :full :scope}
   {:short "v" :full :verbose}
   {:short "P" :full :path}])

(def contributions
  "Map returned by the addon's `(hooks [this])` method.

   `:multi/*` vector values match the `hive-mcp.multi.types/RegistryEntry` ADT
   shape. `:multi/tool` overrides the core `kg` seed so `multi tool=kg`
   dispatches to the digest-tools supertool (handler lazily resolved).

   `:op-schema/carto` is the `:carto/*` op-arg malli bundle READ FROM the shared
   hive-spi core-op registry (`hive-spi.schema.registry`). Carto's own lifecycle
   `install!` owns registry population; this namespace carries NO cartography
   require.

   Decision: 20260429230453-7e7627cc."
  {:multi/verb        (vec (concat kg-verbs enrich-verbs carto-verbs))
   :multi/param-alias param-aliases
   :multi/tool        [{:tool-name "kg"
                        :handler   (fn [params]
                                     ((requiring-resolve 'hive-knowledge.graph.digest-tools/handle-kg) params))
                        :batchable nil}]
   :op-schema/carto   (into {}
                            (filter (comp #{"carto"} namespace key))
                            (reg/registered))})
