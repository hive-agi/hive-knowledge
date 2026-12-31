;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.distill.config
  "The [:kg-lifecycle :distill] config key, read the way crystal synthesis
   reads its own: hive-mcp.config.core/get-in-config resolved at call time.

   Off unless :enabled? is literally true. :model is one provider:model id
   that replaces the synthesis model chain ([:models :synthesis]) for this
   stage; it defaults to `default-model`. :ledger-path is the per-day cap
   ledger file (nil = distill.ledger/default-path)."
  (:require [clojure.string :as str]
            [hive-knowledge.catchup.resolve :as resolve]
            [malli.core :as m]))

(def config-path "Where the distill knobs live in config.edn." [:kg-lifecycle :distill])

(def default-model
  "The shipped crystallizer model (operator decision 2026-12-06): DeepSeek
   v4.1 flash on Venice, provider-qualified the way
   crystal.synthesis/provider-model reads it (`:venice` is in its provider
   set; Venice lists the id `deepseek-v4-1-flash-1017`). The key is the
   host's :venice-api-key secret; with no key or no reachable provider the
   stage skips without spending a cap slot (see distill.core)."
  "venice:deepseek-v4-1-flash-1017")

(def defaults
  "Every knob; the stage is off by default."
  {:enabled?       false
   :mode           :synthesis
   :model          default-model
   :per-wrap-cap   5
   :per-day-cap    50
   :sweep-batch    25
   :entry-duration "short"
   :ledger-path    nil})

(def Config
  "A normalised distill config."
  [:map
   [:enabled? :boolean]
   [:mode :keyword]
   [:model [:maybe :string]]
   [:per-wrap-cap nat-int?]
   [:per-day-cap nat-int?]
   [:sweep-batch nat-int?]
   [:entry-duration [:enum "ephemeral" "short" "medium" "long" "permanent"]]
   [:ledger-path [:maybe :string]]])

(defn- nat-or
  [v dflt]
  (if (nat-int? v) v dflt))

(defn normalize
  "Pure: `raw` (whatever config.edn holds, possibly nil or junk) merged over
   `defaults` with every value checked; an unusable value falls back to its
   default. Strings are accepted for :mode."
  [raw]
  (let [raw (if (map? raw) raw {})
        mode (:mode raw)
        model (:model raw)
        dur (some-> (:entry-duration raw) name)]
    {:enabled?       (true? (:enabled? raw))
     :mode           (cond (keyword? mode) mode
                           (and (string? mode) (not (str/blank? mode))) (keyword mode)
                           :else (:mode defaults))
     :model          (if (and (string? model) (not (str/blank? model)))
                       (str/trim model)
                       (:model defaults))
     :per-wrap-cap   (nat-or (:per-wrap-cap raw) (:per-wrap-cap defaults))
     :per-day-cap    (nat-or (:per-day-cap raw) (:per-day-cap defaults))
     :sweep-batch    (nat-or (:sweep-batch raw) (:sweep-batch defaults))
     :entry-duration (if (#{"ephemeral" "short" "medium" "long" "permanent"} dur)
                       dur
                       (:entry-duration defaults))
     :ledger-path    (let [p (:ledger-path raw)]
                       (when (and (string? p) (not (str/blank? p))) (str/trim p)))}))

(m/=> normalize [:=> [:cat :any] Config])

(defn read-config
  "The live distill config. `get-in-config` is (fn [path]) -> value; by
   default hive-mcp.config.core/get-in-config, resolved now. No host or a
   throwing reader answers the defaults (disabled)."
  ([] (read-config (resolve/try-resolve-sym 'hive-mcp.config.core/get-in-config)))
  ([get-in-config]
   (normalize (when get-in-config
                (try (get-in-config config-path) (catch Throwable _ nil))))))

(m/=> read-config [:function
                   [:=> [:cat] Config]
                   [:=> [:cat [:maybe ifn?]] Config]])
