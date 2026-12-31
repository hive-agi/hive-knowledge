;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.config
  "The [:kg-lifecycle :communities] config key: which Louvain kernel the
   community port runs. Read the way distill.config reads its own key:
   hive-mcp.config.core/get-in-config resolved at call time, so a config
   change takes effect on the next run.

     {:kg-lifecycle {:communities {:louvain-kernel :csr}}}

   :louvain-kernel
     :csr        (default) algo.louvain-csr, the flat-array snapshot kernel
     :reference  algo.louvain, the map-based reference implementation
   Any other value, a missing key, no host or a throwing reader answers the
   default."
  (:require [hive-knowledge.catchup.resolve :as resolve]
            [malli.core :as m]))

(def config-path "Where the community knobs live in config.edn." [:kg-lifecycle :communities])

(def louvain-kernels "Selectable Louvain kernels." #{:csr :reference})

(def defaults "The snapshot kernel is the default." {:louvain-kernel :csr})

(def Config
  "A normalised communities config."
  [:map [:louvain-kernel (into [:enum] louvain-kernels)]])

(defn normalize
  "Pure: whatever config.edn holds -> Config. Strings are accepted for the
   kernel; an unknown kernel falls back to the default."
  [raw]
  (let [k (:louvain-kernel (if (map? raw) raw {}))
        k (if (string? k) (keyword k) k)]
    {:louvain-kernel (if (contains? louvain-kernels k) k (:louvain-kernel defaults))}))

(m/=> normalize [:=> [:cat :any] Config])

(defn read-config
  "The live communities config. `get-in-config` is (fn [path]) -> value; by
   default hive-mcp.config.core/get-in-config, resolved now."
  ([] (read-config (resolve/try-resolve-sym 'hive-mcp.config.core/get-in-config)))
  ([get-in-config]
   (normalize (when get-in-config
                (try (get-in-config config-path) (catch Throwable _ nil))))))

(m/=> read-config [:function
                   [:=> [:cat] Config]
                   [:=> [:cat [:maybe ifn?]] Config]])
