;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.memory.proximum-context
  "Proximum-based dispatch context enrichment.

   Provides semantic context for ling dispatch by querying:
   1. The active memory store for semantically similar entries
   2. Codebase-map (analysis bridge) for local call-graph topology

   Extension points:
   Registry keys: :px/dispatch-context (build-dispatch-context)
                  :px/topology (topology-context)

   Pure-ish: resolves stores lazily, no global state."
  (:require [taoensso.timbre :as log]
            [clojure.string :as str]
            [hive-knowledge.init :as init]
            [hive-dsl.result :refer [rescue]]
            [hive-dsl.resolve :refer [try-resolve]]
            [hive-knowledge.host.analysis :as analysis]
            [hive-knowledge.host.degrade :as degrade]
            [hive-knowledge.host.memory-store :as memory-store]))

;; =============================================================================
;; Internal Resolution
;; =============================================================================

(defn- get-active-store
  "The host's active (:default) memory store, or nil when none is registered
   (counted as a degradation)."
  []
  (or (rescue nil (when (memory-store/store-set?) (memory-store/get-store)))
      (do (degrade/record! :memory/active-store) nil)))

(defn- get-memory-store
  "Resolve the active memory store, falling back to the hive-knowledge store, or nil."
  []
  (rescue nil
    (or (get-active-store)
        (init/get-store))))

;; =============================================================================
;; Semantic Context from Proximum
;; =============================================================================

(defn- search-similar-entries
  "Query memory store for entries semantically similar to task description.
   Returns top-k results as [{:id :content :score :tags}]."
  [task-text {:keys [k project-id] :or {k 5}}]
  (try
    (when-let [store (get-memory-store)]
      (let [search-fn (try-resolve 'hive-mcp.protocols.memory/search-similar)]
        (when search-fn
          (->> (search-fn store task-text
                          (cond-> {:k k :limit k}
                            project-id (assoc :project-id project-id)))
               (mapv (fn [entry]
                       {:id      (:id entry)
                        :content (let [c (:content entry)]
                                   (when c (subs c 0 (min 500 (count c)))))
                        :score   (:score entry)
                        :tags    (:tags entry)
                        :type    (:type entry)}))))))
    (catch Exception e
      (log/debug "search-similar-entries failed:" (.getMessage e))
      [])))

;; =============================================================================
;; Topology Context from Codebase-Map
;; =============================================================================

(defn topology-context
  "Local call-graph neighborhood of the given files.

   Outlines each file with hive-shape (no host needed), then asks the host's
   analysis composite (`callers` and `calls`, contributed by clj-kondo-mcp)
   for the top functions. A missing composite command is counted by
   hive-knowledge.host.analysis and leaves :call-graph empty.

   Input:  {:keys [file-paths scope]}
   Output: {:namespaces [str] :functions n :call-graph [{:fn :callers :callees}]
            :file-count n}, or nil for no files

   Registry key: :px/topology"
  [{:keys [file-paths]}]
  (try
    (when (seq file-paths)
      (let [outline  (try-resolve 'hive-shape.core/outline)
            outlined (when outline
                       (->> file-paths
                            (take 5) ;; bound for perf
                            (keep (fn [fp] (rescue nil (assoc (outline {:file (str fp)}) :file (str fp)))))
                            vec))
            _        (when-not outline (degrade/record! :shape/outline))
            fns      (->> outlined
                          (mapcat (fn [{:keys [ns forms file]}]
                                    (->> forms
                                         (filter #(#{:defn :defn-} (:type %)))
                                         (map #(hash-map :ns (str ns) :name (str (:name %)) :file file)))))
                          (take 20)
                          vec)
            namespaces (->> outlined (keep :ns) (map str) distinct vec)
            call-info  (->> (take 5 fns)
                            (mapv (fn [{:keys [ns name file]}]
                                    (let [q {:path file :ns ns :var_name name}]
                                      {:fn      (str ns "/" name)
                                       :callers (vec (:callers (analysis/run "callers" q)))
                                       :callees (vec (:calls (analysis/run "calls" q)))}))))]
        {:namespaces namespaces
         :functions  (count fns)
         :call-graph call-info
         :file-count (count file-paths)}))
    (catch Exception e
      (log/debug "topology-context failed:" (.getMessage e))
      nil)))

;; =============================================================================
;; Combined Dispatch Context
;; =============================================================================

(defn build-dispatch-context
  "Build enriched context for ling dispatch by combining:
   1. Proximum semantic search (similar memories)
   2. Codebase topology (callers/callees)

   Input: {:keys [task-description file-paths scope project-id k]
           :or {k 5}}
   Output: {:semantic-context str
            :topology-context str
            :combined str}

   Registry key: :px/dispatch-context"
  [{:keys [task-description file-paths scope project-id k]
    :or {k 5}}]
  (try
    (let [;; 1. Semantic search
          similar (when task-description
                    (search-similar-entries task-description
                                            {:k k :project-id project-id}))
          semantic-block (when (seq similar)
                           (str "## Relevant Context (from memory)\n\n"
                                (str/join "\n\n"
                                          (map-indexed
                                           (fn [i entry]
                                             (str (inc i) ". **[" (:type entry) "]** "
                                                  "(score: " (format "%.2f" (double (or (:score entry) 0))) ")\n"
                                                  (:content entry)))
                                           similar))))
          ;; 2. Topology
          topo (when (seq file-paths)
                 (topology-context {:file-paths file-paths :scope scope}))
          topo-block (when topo
                       (str "## Codebase Topology\n\n"
                            "Files: " (:file-count topo) ", "
                            "Functions: " (:functions topo) ", "
                            "Namespaces: " (str/join ", " (:namespaces topo))
                            (when (seq (:call-graph topo))
                              (str "\n\nCall graph:\n"
                                   (str/join "\n"
                                             (map (fn [{:keys [fn callers callees]}]
                                                    (str "- `" fn "` "
                                                         "← " (count (or callers [])) " callers, "
                                                         "→ " (count (or callees [])) " callees"))
                                                  (:call-graph topo)))))))
          ;; Combine
          blocks (filterv some? [semantic-block topo-block])
          combined (when (seq blocks)
                     (str/join "\n\n---\n\n" blocks))]
      {:semantic-context semantic-block
       :topology-context topo-block
       :combined combined
       :semantic-count (count (or similar []))
       :topology topo})
    (catch Exception e
      (log/warn "build-dispatch-context failed:" (.getMessage e))
      {:combined nil :error (.getMessage e)})))
