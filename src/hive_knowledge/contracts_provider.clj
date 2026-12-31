;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.contracts-provider
  "Boundary — reifies the hive-contracts ports over this repo's implementations.

   This is the ONLY namespace that may be named by the seam. Consumers call
   hive-contracts.registry; nothing outside this file needs to know that
   hive-knowledge is what satisfies it.

   Requires are lazy (`requiring-resolve`) so that registering a port does not
   drag its whole subsystem onto the classpath at init time."
  (:require [hive-contracts.ports :as p]
            [hive-contracts.registry :as r]
            [taoensso.timbre :as log]
            [malli.core :as m]))

(defn- resolve-fn
  [sym]
  (try (requiring-resolve sym)
       (catch Throwable e
         (log/warn "hive-knowledge.contracts-provider: cannot resolve" sym "-" (ex-message e))
         nil)))

(defn- call
  "Invoke `sym` with `args`, or return `fallback` when it cannot be resolved.
   Keeps a partially-installed repo degrading per-port rather than failing."
  [sym fallback args]
  (if-let [f (resolve-fn sym)]
    (apply f args)
    fallback))

;; =============================================================================
;; Reifications
;; =============================================================================

(defrecord KnowledgeCodeIntel []
  p/ICodeIntel
  (resolve-lsp-data [_ params]
    (call 'hive-knowledge.lsp-inference.core/resolve-lsp-data
          (p/unavailable :ICodeIntel)
          [params]))
  (protocol-implementation-graph [_ var-defs]
    (call 'hive-knowledge.lsp-inference.graph/protocol-implementation-graph
          nil
          [var-defs])))

(defrecord KnowledgeCompressor []
  p/ICompressor
  (aggressive-filter [_ content lang]
    (call 'hive-knowledge.basic-tools.compression/aggressive-filter
          content
          [content lang])))

(defrecord KnowledgeGraphAlgos []
  p/IGraphAlgos
  (group-min-cut [this edges weight-fn source-group sink-group]
    (p/group-min-cut this edges weight-fn source-group sink-group nil))
  (group-min-cut [_ edges weight-fn source-group sink-group opts]
    (call 'hive-knowledge.graph-algos.algo.max-flow/group-min-cut
          {:err (p/unavailable :IGraphAlgos)}
          [edges weight-fn source-group sink-group opts])))

(defrecord KnowledgeKondoTypes []
  p/IKondoTypes
  (emit-types! [_ project-root opts]
    (if-let [f (resolve-fn 'hive-knowledge.audit.malli-kondo-types/emit-types!)]
      (apply f project-root (mapcat identity opts))
      {:status :noop :path nil :ns-count 0 :fn-count 0})))

(defrecord KnowledgeMemoryResolve []
  p/IMemoryResolve
  (get-memory-entry [_ id]
    (call 'hive-knowledge.catchup.resolve/get-memory-entry nil [id])))

(defrecord KnowledgeMemoryAnchors []
  p/IMemoryAnchors
  ;; Neutral answers, not Unavailable envelopes: anchor-annotate folds these
  ;; into carto payloads, and {:anchors {}} is its identity.
  (anchors-for [_ query]
    (if-let [f (resolve-fn 'hive-knowledge.memory.anchors/->memory-anchors)]
      (p/anchors-for (f) query)
      {:anchors {}}))
  (anchor-write! [_ anchors]
    (if-let [f (resolve-fn 'hive-knowledge.memory.anchors/->memory-anchors)]
      (p/anchor-write! (f) anchors)
      {:written 0 :skipped (count anchors)})))

(defrecord KnowledgeStructural []
  p/IStructural
  ;; structural.core/{outline,ns-declaration,extract-form} are `def` aliases
  ;; onto structural.nav / structural.match; targeting core keeps this reify
  ;; pinned to the published facade rather than its current backing ns.
  (outline [_ params]
    (call 'hive-shape.core/outline nil [params]))
  (ns-declaration [_ params]
    (call 'hive-shape.core/ns-declaration nil [params]))
  (extract-form [_ params]
    (call 'hive-shape.core/extract-form nil [params]))
  (file-outline [_ source]
    (call 'hive-shape.parse.forms/file-outline nil [source]))
  (discover-source-roots [_ project-dir]
    (call 'hive-shape.fs.ops/discover-source-roots nil [project-dir]))
  (guess-project-dir [_ scope]
    (call 'hive-shape.fs.ops/guess-project-dir nil [scope]))
  (parse-qn [_ qn]
    (call 'hive-shape.fs.ops/parse-qn nil [qn]))
  (resolve-ns-to-file [_ ns-part project-dir]
    (call 'hive-shape.fs.ops/resolve-ns-to-file nil [ns-part project-dir]))
  (resolve-ns-to-file [_ ns-part project-dir roots]
    (call 'hive-shape.fs.ops/resolve-ns-to-file nil [ns-part project-dir roots])))

;; =============================================================================
;; Installation
;; =============================================================================

(defn register-providers!
  "Install hive-knowledge as the provider for every hive-contracts port.
   Idempotent. Returns the set of registered port keys."
  []
  (let [impls {:ICodeIntel     (->KnowledgeCodeIntel)
               :ICompressor    (->KnowledgeCompressor)
               :IGraphAlgos    (->KnowledgeGraphAlgos)
               :IKondoTypes    (->KnowledgeKondoTypes)
               :IMemoryResolve (->KnowledgeMemoryResolve)
               :IMemoryAnchors (->KnowledgeMemoryAnchors)
               :IStructural    (->KnowledgeStructural)}]
    (doseq [[port impl] impls]
      (r/register! port impl))
    (log/info "hive-knowledge.contracts-provider: registered" (count impls) "ports")
    (set (keys impls))))

(def PortKey
  "The hive-contracts port keys this repo provides."
  [:enum :ICodeIntel :ICompressor :IGraphAlgos :IKondoTypes :IMemoryResolve :IMemoryAnchors :IStructural])

(m/=> register-providers! [:=> [:cat] [:set PortKey]])
