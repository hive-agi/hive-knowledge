;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.activation.defaults
  "The starter ActivationRule set, as data.

   Each entry answers one \"the agent is about to do X\" with \"these memories
   should already be in front of it\". They are ordinary registry data — edit,
   drop or extend without touching the engine.

   `docs/fleet-routing.edn` holds 148 further intent triggers in prose, already
   shaped as condition-to-project; folding those in is a data exercise against
   this same registry."
  (:require [hive-knowledge.activation.registry :as reg]
            [malli.core :as m]))

(def default-rules
  "Condition-to-memory rules installed at addon init.

   ## Why every rule pins with `:logic` and none with `:spread`

   A PIN carries the entry's whole body. Spreading the PIN set therefore spends
   thousands of characters on second-order guesses, which is the opposite of
   what the spread was added for. The neighbourhood rides the FRONTIER instead,
   at roughly 80 characters a proposal, and the engine computes that from
   whatever these rules resolved regardless of the kind they asked for.

   So `{:kind :spread}` belongs on a goal that genuinely wants neighbours IN
   FULL, and no starter rule does.

   ## Path-shaped conditions

   `task-signal` word-splits `:file` / `:file_path` / `:path` / `:paths` and
   expands `-`, `_` and `.` compounds, so touching
   `hive_knowledge/activation/engine.clj` contributes `activation`, `engine`,
   `clj` and so on. A file-shaped rule is therefore an ordinary `:cues` rule
   over the tokens a path decomposes into; `:cues-all` is what makes one
   specific, since `edn` alone matches most of the fleet's config."
  [{:id :carto-first
    :when {:tool #{"code"} :cues #{"carto"}}
    :then {:goal {:tags ["carto-manual"]} :lane :floor :cap 2}
    :cooldown 30}

   {:id :structural-edit
    :when {:tool #{"code"} :cues #{"write-form" "refactor-tx" "insert-form"
                                   "delete-form" "rename-symbol" "move-forms"}}
    :then {:goal {:tags ["carto"] :type :convention} :lane :floor :cap 2}
    :cooldown 20}

   {:id :test-discipline
    :when {:cues #{"test" "deftest" "kaocha" "trifecta"}}
    :then {:goal {:tags ["testing"] :type :axiom} :lane :floor :cap 2}
    :cooldown 25}

   {:id :release-path
    :when {:cues #{"release" "deploy" "bump" "clojars" "gitea"}}
    :then {:goal {:tags ["release"] :type :convention} :lane :floor :cap 2}
    :cooldown 25}

   {:id :addon-boundary
    :when {:cues #{"addon" "iaddon" "manifest"}}
    :then {:goal {:tags ["iaddon"]} :lane :floor :cap 2}
    :cooldown 30}

   {:id :fleet-routing
    :when {:cues #{"deps" "config" "edn"}}
    :then {:goal {:tags ["fleet-index"]} :lane :floor :cap 2}
    :cooldown 40}

   ;; Path-shaped: these fire on the FILE a call names, not on its verb.
   {:id :deps-hygiene
    :when {:cues-all #{"deps" "edn"}}
    :then {:goal {:tags ["deps"] :type :convention} :lane :floor :cap 2}
    :cooldown 30}

   {:id :secrets-surface
    :when {:cues #{"secret" "sealedsecret" "kubeseal" "credentials" "pass"}}
    :then {:goal {:tags ["secrets"] :type :axiom} :lane :floor :cap 2}
    :cooldown 15}

   {:id :k8s-manifest
    :when {:cues #{"kustomization" "kustomize" "argocd" "helm" "manifests"}}
    :then {:goal {:tags ["k8s"] :type :convention} :lane :floor :cap 2}
    :cooldown 30}

   {:id :schema-contract
    :when {:cues #{"malli" "schema" "schemas" "contract"}}
    :then {:goal {:tags ["malli"]} :lane :floor :cap 2}
    :cooldown 30}])

(defn install!
  "Register every default rule. Idempotent — the registry is keyed by :id.
   Returns the count installed."
  []
  (reg/register-many! default-rules))

(m/=> install! [:=> [:cat] [:int {:min 0}]])
