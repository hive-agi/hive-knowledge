;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.ling-owned
  "Which unfinished branches belong to a live ling rather than the stopping
   session: a branch whose worktree holds a live ling's cwd.

     *live-ling-cwds*  port: () -> #{cwd} of live lings, or nil when unknown
     owned?            pure: is worktree `wt` the home of one of `cwds`
     remove-owned      pure: drop records whose :worktree a live ling owns"
  (:require [clojure.string :as str]
            [malli.core :as m]))

(def live-statuses
  "Ling statuses that count as live."
  #{:starting :idle :working :busy :blocked})

(defn- registry-cwds
  "Live ling cwds read from the host's slave registry, resolved at call time.
   nil when the host is absent or the read fails."
  []
  (try
    (when-let [all (requiring-resolve 'hive-mcp.swarm.datascript.queries/get-all-slaves)]
      (into #{}
            (comp (filter #(live-statuses (:slave/status %)))
                  (keep :slave/cwd)
                  (remove str/blank?))
            (all)))
    (catch Throwable _registry-unreadable-means-unknown nil)))

(def ^:dynamic *live-ling-cwds*
  "Port: zero-arg fn returning the set of live ling cwds, or nil when unknown."
  registry-cwds)

(defn- path-of [s]
  (.normalize (.toAbsolutePath (java.nio.file.Paths/get (str s) (make-array String 0)))))

(defn owned?
  "True when a cwd in `cwds` is worktree `wt` or lies beneath it, compared by
   path segment. False for a blank `wt`. Pure."
  [wt cwds]
  (boolean
   (when-not (str/blank? (str wt))
     (let [w (path-of wt)]
       (some #(and (not (str/blank? (str %)))
                   (.startsWith ^java.nio.file.Path (path-of %) ^java.nio.file.Path w))
             cwds)))))

(m/=> owned? [:=> [:cat :any [:maybe [:sequential :any]]] :boolean])

(defn remove-owned
  "`records` without those whose :worktree a cwd in `cwds` owns. Pure."
  [records cwds]
  (if (seq cwds)
    (into [] (remove #(owned? (:worktree %) (seq cwds))) records)
    (vec records)))

(m/=> remove-owned [:=> [:cat [:sequential [:map {:closed false}]] [:maybe [:set :string]]]
                    [:vector [:map {:closed false}]]])
