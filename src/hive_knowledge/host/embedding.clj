(ns hive-knowledge.host.embedding
  "The host's embedding provider, soft-resolved.

   hive-mcp keeps the active provider in hive-mcp.embeddings.active (the
   provider protocol itself is hive-spi.embeddings.ports/EmbeddingProvider).
   `embed-text` answers the vector for a text, or nil when no host or no
   provider is there; a nil is counted as a degradation
   (hive-knowledge.host.degrade, seam :embedding/no-provider), never passed
   off as an embedding that happened."
  (:require [hive-addon.host :as host]
            [hive-knowledge.host.degrade :as degrade]
            [malli.core :as m]
            [taoensso.timbre :as log]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(host/defsoft get-embedding-provider 'hive-mcp.embeddings.active/get-embedding-provider
  :absent (constantly nil))

(host/defsoft provider-embed-text 'hive-mcp.embeddings.active/embed-text
  :absent (constantly nil))

(defn embed-text
  "The embedding vector for `text` from the host's active provider, or nil
   when there is no provider or the provider failed. Every nil is counted."
  [text]
  (if-let [provider (get-embedding-provider)]
    (try
      (or (provider-embed-text provider text)
          (do (degrade/record! :embedding/failed {:reason :nil-vector}) nil))
      (catch Exception e
        (log/debug "embed-text failed:" (ex-message e))
        (degrade/record! :embedding/failed {:message (ex-message e)})
        nil))
    (do (degrade/record! :embedding/no-provider) nil)))

(defn available?
  "True when the host's embedding namespace is on the classpath right now."
  []
  (host/available? 'hive-mcp.embeddings.active/get-embedding-provider))

(m/=> embed-text [:=> [:cat [:maybe :string]] :any])
(m/=> available? [:=> [:cat] :boolean])
