;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.hydrate.preview
  "Hydration adapter — fetches node content from the vectordb facade.

   IO surface. Pure preview projection (first 2 lines, ≤200 chars) lives in
   `preview-of`. Mode :none returns metadata only; :preview slices content;
   :full returns the entire payload.

   Uses requiring-resolve to keep hive-knowledge decoupled from a hard
   dep on hive-mcp at compile time — same pattern used by graph/subgraph."
  (:require [hive-dsl.result :as r]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-knowledge.graph-algos.schema :as gs]
            [malli.core :as m]))

(def ^:const preview-line-limit 2)
(def ^:const preview-char-limit 200)

(defn preview-of
  "Take first N lines, truncate at char limit."
  [content]
  (when content
    (let [lines (->> (str/split-lines content)
                     (take preview-line-limit)
                     (str/join "\n"))]
      (if (> (count lines) preview-char-limit)
        (str (subs lines 0 preview-char-limit) "…")
        lines))))

(m/=> preview-of [:=> [:cat :any] [:maybe :string]])

(defn- fetch-entry
  [id]
  (try
    (when-let [get-entry (requiring-resolve 'hive-mcp.vectordb.facade/get-entry-by-id)]
      (get-entry id))
    (catch Exception e
      (log/warn "preview hydrate failed for" id ":" (.getMessage e))
      nil)))

(defn- shape
  [mode {:keys [id content type tags scope]}]
  (case mode
    :none    {:id id :type type :tags tags :scope scope}
    :preview {:id id :type type :tags tags :scope scope
              :preview (preview-of content)}
    :full    {:id id :type type :tags tags :scope scope
              :content content}))

(defn hydrate
  "Fetch + shape entries by mode.

   ids  - seq of node ids
   mode - :none | :preview | :full

   Returns Result<[{...}]>. Missing ids are skipped (logged), not errored."
  [ids mode]
  (cond
    (not (#{:none :preview :full} mode))
    (r/err :invalid-mode {:mode mode})

    (empty? ids)
    (r/ok [])

    :else
    (r/ok
     (into []
           (keep (fn [id]
                   (when-let [entry (fetch-entry id)]
                     (shape mode (assoc entry :id id)))))
           ids))))

(m/=> hydrate [:=> [:cat [:sequential :any] :any] gs/HydrateResult])
