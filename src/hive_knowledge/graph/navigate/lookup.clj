;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.navigate.lookup
  "Shared primitive lookup layer for graph.navigate.* submodules.

   IO bridges (requiring-resolve against hive-mcp KG + vectordb), JSON
   helpers, result-map constructors, edge/neighbor adapters, and the
   node-preview composition used by composite commands.

   Semipublic: siblings in graph.navigate.* require these."
  (:require [hive-knowledge.catchup.resolve :as resolve]
            [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [hive-addon.host :as host]
            [hive-knowledge.host.kg :as host-kg]
            [malli.core :as m]
            [hive-knowledge.graph.schemas :as gs]))

;; =============================================================================
;; IO Bridges (requiring-resolve, same pattern as subgraph.clj)
;; =============================================================================

(defn try-resolve "Resolve a symbol lazily. Returns var or nil.
   Alias of hive-addon.host/resolve-var, which is the fleet's single copy." [& args] (apply host/resolve-var args))

(defn get-edges-from "Edges leaving `node-id`, or nil when the host is absent.
   Declared once in hive-knowledge.host.kg." [& args] (apply host-kg/get-edges-from args))

(defn get-edges-to "Edges entering `node-id`, or nil when the host is absent.
   Declared once in hive-knowledge.host.kg." [& args] (apply host-kg/get-edges-to args))

(defn get-entry [id]
  (resolve/get-memory-entry id))

;; =============================================================================
;; JSON + result-map helpers
;; =============================================================================

(defn to-json [data]
  (if-let [write-str (try-resolve 'clojure.data.json/write-str)]
    (write-str data)
    (pr-str data)))

(defn text-result [data]
  {:type "text" :text (to-json data)})

(defn error-result [msg]
  {:type "text" :text (to-json {:error msg})})

(defn from-json
  "Parse JSON string to data. Falls back to nil."
  [s]
  (when (string? s)
    (if-let [read-str (try-resolve 'clojure.data.json/read-str)]
      (rescue nil
        (read-str s :key-fn keyword))
      nil)))

(def core-kg-handler-names
  "Core KG command -> name of the single-op handler in `hive-mcp.tools.kg`.
   Same targets the kg supertool uses for its previously proxied commands
   (digest-tools/handle-core-kg-proxy, MKG-P2.4)."
  {"edge"               "handle-kg-add-edge"
   "impact"             "handle-kg-impact-analysis"
   "stats"              "handle-kg-stats"
   "path"               "handle-kg-find-path"
   "context"            "handle-kg-node-context"
   "promote"            "handle-kg-promote"
   "reground"           "handle-kg-reground"
   "remove-edge"        "handle-kg-remove-edge"
   "cleanup-synthetics" "handle-kg-cleanup-synthetics"
   "traverse"           "handle-kg-traverse"
   "subgraph"           "handle-kg-subgraph"})

(defn resolve-kg-handler
  "Resolve a handler fn from hive-mcp.tools.kg by name. Soft: returns the
   var, or nil when the host is absent."
  [fn-name]
  (try-resolve (symbol "hive-mcp.tools.kg" fn-name)))

(defn proxy-to-core
  "Delegate a command to the matching single-op handler in hive-mcp's
   `hive-mcp.tools.kg` primitives (the retired consolidated.kg layer is no
   longer involved). The handler is soft-resolved; an unmapped command or an
   absent host answers \"Core KG handler not available\".

   The 2-arity takes the resolver as a port (fn-name -> handler or nil) so
   callers and tests can inject a stub."
  ([params]
   (proxy-to-core resolve-kg-handler params))
  ([resolve-handler params]
   (if-let [handler (some-> (get core-kg-handler-names (some-> (:command params) name))
                            resolve-handler)]
     (handler params)
     (error-result "Core KG handler not available"))))

;; =============================================================================
;; Graph helpers
;; =============================================================================

(defn edge->neighbor
  "Extract neighbor ID from edge relative to current node."
  [edge current-id]
  (if (= (:kg-edge/from edge) current-id)
    (:kg-edge/to edge)
    (:kg-edge/from edge)))

(defn edge->node-view
  "Client-facing per-edge view relative to current-id: the neighbor id plus
   confidence/scope, and the free-text :predicate when present (open :relates
   edges). Predicate is omitted for structural relations so it adds no noise."
  [edge current-id]
  (cond-> {:node-id    (edge->neighbor edge current-id)
           :confidence (:kg-edge/confidence edge)
           :scope      (:kg-edge/scope edge)}
    (:kg-edge/predicate edge) (assoc :predicate (:kg-edge/predicate edge))))

(defn adjacent-edges
  "Get edges adjacent to node in given direction."
  [node-id direction]
  (case direction
    :outgoing (or (get-edges-from node-id) [])
    :incoming (or (get-edges-to node-id) [])
    :both     (concat (or (get-edges-from node-id) [])
                      (or (get-edges-to node-id) []))))

(defn filter-edges
  "Apply quality gates to edges."
  [edges {:keys [min-confidence exclude-relations relations]}]
  (cond->> edges
    min-confidence     (filter #(>= (or (:kg-edge/confidence %) 1.0) min-confidence))
    exclude-relations  (remove #(contains? exclude-relations (:kg-edge/relation %)))
    relations          (filter #(contains? relations (:kg-edge/relation %)))))

;; =============================================================================
;; node-preview (used by composite commands)
;; =============================================================================

(defn node-preview
  "Build compact preview for a node: type, tags, first 2 non-blank lines."
  [id]
  (when-let [entry (get-entry id)]
    {:id      id
     :type    (or (:type entry) "unknown")
     :tags    (vec (take 5 (or (:tags entry) [])))
     :preview (let [content (cond
                              (nil? (:content entry)) ""
                              (string? (:content entry)) (:content entry)
                              :else (pr-str (:content entry)))]
                (->> (str/split-lines content)
                     (remove str/blank?)
                     (take 2)
                     (str/join "\n")))}))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> get-entry [:=> [:cat :any] [:maybe :map]])
(m/=> try-resolve [:=> [:cat :any] [:maybe [:fn {:error/message "should be a Var"} var?]]])
(m/=> get-edges-from [:=> [:cat :any] [:maybe [:sequential :any]]])
(m/=> get-edges-to [:=> [:cat :any] [:maybe [:sequential :any]]])
(m/=> to-json [:=> [:cat :any] :string])
(m/=> text-result [:=> [:cat :any] gs/McpText])
(m/=> error-result [:=> [:cat :any] gs/McpText])
(m/=> from-json [:=> [:cat :any] :any])
;; Answers the resolved var, or nil when the host is absent.
(m/=> resolve-kg-handler [:=> [:cat :string] [:maybe ifn?]])
;; The resolved handler's answer passes through untouched, so the honest output
;; is :any; the fallback is an McpText error.
(m/=> proxy-to-core [:function
                     [:=> [:cat :map] :any]
                     [:=> [:cat ifn? :map] :any]])
(m/=> edge->neighbor [:=> [:cat gs/Edge :any] [:maybe :string]])
(m/=> edge->node-view [:=> [:cat gs/Edge :any] gs/NodeView])
(m/=> adjacent-edges [:=> [:cat :any gs/Direction] gs/Edges])
(m/=> filter-edges [:=> [:cat [:maybe gs/Edges] gs/FilterOpts] [:maybe gs/Edges]])
(m/=> node-preview [:=> [:cat :any] [:maybe gs/NodePreview]])
