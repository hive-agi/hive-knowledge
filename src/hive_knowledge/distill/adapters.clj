;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.distill.adapters
  "Crystallizer port selection (amendment A2). A crystallizer is a fn
   (fn [view members]) -> CrystallizerAnswer. `crystallizer` builds one from
   the distill config, dispatching on its :mode; an adapter is added with a
   defmethod in its own namespace (`:synthesis` lives in
   hive-knowledge.distill.synthesis) and the orchestrator is never edited.

   An unknown mode yields a crystallizer that refuses with :cause
   :unavailable, so nothing is recorded and nothing is written."
  (:require [malli.core :as m]))

(defmulti crystallizer
  "Build the crystallizer fn for `cfg` (a normalised distill config) and
   `ctx` (adapter-specific dependencies; nil = the live host)."
  (fn [cfg _ctx] (:mode cfg)))

(defmethod crystallizer :default
  [cfg _ctx]
  (fn [_view _members]
    {:action :refuse :cause :unavailable
     :reason (str "no crystallizer adapter for mode " (pr-str (:mode cfg)))}))

(defn modes
  "The modes an adapter is registered for."
  []
  (set (remove #{:default} (keys (methods crystallizer)))))

(m/=> modes [:=> [:cat] [:set :keyword]])
