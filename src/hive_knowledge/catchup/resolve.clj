;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.catchup.resolve
  "Shared requiring-resolve helpers for hive-mcp dependencies.

   hive-knowledge depends on hive-mcp at runtime but not at compile time.
   These helpers bridge the gap via requiring-resolve.

   Extracted to eliminate duplication across enrichment.clj and synthesis.clj."
  (:require [hive-dsl.result :refer [try-effect ok? rescue]]
            [taoensso.timbre :as log]
            [malli.core :as m]
            [hive-addon.host :as host]
            [hive-knowledge.host.degrade :as degrade]))

(defn try-resolve-sym "Attempt to resolve a fully-qualified symbol via requiring-resolve.
   Returns the resolved var or nil on failure.
   Alias of hive-addon.host/resolve-var, which is the fleet's single copy." [& args] (apply host/resolve-var args))

(defn resolve!
  "Resolve a fully-qualified symbol or throw.
   Use when the dependency is required (not optional)."
  [sym]
  (or (try-resolve-sym sym)
      (throw (ex-info (str "Required dependency not available: " sym) {:sym sym}))))

;; =============================================================================
;; Vector-store entry lookup (backend-agnostic)
;; =============================================================================
;;
;; All hive-knowledge code paths that need to fetch a memory entry by ID must
;; go through the active backend (Chroma, Qdrant, Milvus, …). Hardcoding
;; hive-mcp.chroma.crud/get-entry-by-id caused 'HTTP Error' spam at wrap-time
;; whenever the active backend wasn't Chroma. This single function is the
;; backend-agnostic entry point — call sites should not re-invent it.

(defn- memory-entry-resolver
  "The facade's entry reader, resolved per call so a host that loads later is
   seen; nil (counted) when the facade is absent."
  []
  (or (try-resolve-sym 'hive-mcp.vectordb.facade/get-entry-any-store)
      (try-resolve-sym 'hive-mcp.vectordb.facade/get-entry-by-id)
      (do (degrade/record! :memory/facade) nil)))

(defn get-memory-entry
  "Fetch a memory entry by ID via the active vector-store backend.
   Returns the entry map or nil on miss/failure. Never throws.

   Errors surface via log/warn (not silently swallowed) so that backend
   misconfiguration doesn't hide behind empty wrap synthesis."
  [id]
  (when-let [f (memory-entry-resolver)]
    (let [r (try-effect (f id))]
      (if (ok? r)
        (:ok r)
        (do (log/warn "get-memory-entry failed for" id ":" (:message r))
            nil)))))

(m/=> resolve!
  [:=> [:cat [:qualified-symbol {:gen/elements ['clojure.core/inc 'clojure.core/str]}]]
   [:fn #(instance? clojure.lang.Var %)]])

(m/=> get-memory-entry [:=> [:cat :any] [:maybe :map]])

(m/=> try-resolve-sym
  [:=> [:cat :qualified-symbol]
   [:maybe [:fn #(instance? clojure.lang.Var %)]]])
