;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.kanban.depth
  "Depth calculation for kanban tasks — surfaces the 'submerged iceberg'.
   Queries KG edges for each task and returns a depth score + indicator.

   Opt-in via :include_depth parameter. Without it, list responses are unchanged."
  (:require [clojure.data.json :as json]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-knowledge.kanban.schemas :as ks]))

;; --- Infrastructure -----------------------------------------------------------

(defn- resolve-api!
  "Resolve a symbol via requiring-resolve. Returns Result."
  [sym]
  (if-let [v (r/guard Exception nil (requiring-resolve sym))]
    (r/ok v)
    (r/err :kanban/dependency-unavailable {:symbol sym})))

;; --- Domain Constants ---------------------------------------------------------

(def ^:private max-tasks-for-depth
  "Max tasks to calculate depth for (prevents unbounded KG queries)."
  50)

(def ^:private decision-relations
  "Relations that link to decisions/conventions."
  #{:implements :derived-from})

(def ^:private file-relations
  "Relations that link to file provenance."
  #{:applies-to})

(def ^:private task-dep-relations
  "Relations that link to other tasks as dependencies."
  #{:depends-on})

;; --- Pure Calculations --------------------------------------------------------

(defn- log-scale
  "Log-scale normalization: maps edge-count to 0.0-1.0 range.
   0 edges = 0.0, 1 edge = ~0.3, 5 edges = ~0.7, 10+ edges = ~0.9."
  [n]
  (if (zero? n)
    0.0
    (min 1.0 (/ (Math/log (inc n)) (Math/log 12.0)))))

(defn- depth-indicator
  "Compact indicator for depth score.
   . (shallow) .. (light) :. (moderate) :: (deep) * (clustered)."
  [score cluster-id]
  (if cluster-id
    "*"
    (cond
      (< score 0.2) "."
      (< score 0.4) ".."
      (< score 0.6) ":."
      :else          "::")))

;; --- KG Queries ---------------------------------------------------------------

(defn- get-edges-for-task
  "Query all outgoing + incoming KG edges for a task-id.
   Returns {:outgoing [...] :incoming [...]}."
  [task-id]
  (let [get-from (:ok (resolve-api! 'hive-mcp.knowledge-graph.edges/get-edges-from))
        get-to   (:ok (resolve-api! 'hive-mcp.knowledge-graph.edges/get-edges-to))]
    {:outgoing (if get-from (r/rescue [] (get-from task-id)) [])
     :incoming (if get-to   (r/rescue [] (get-to task-id))   [])}))

(defn- detect-cluster-id
  "Check if task belongs to an emergence cluster via :projects-to edges."
  [edges]
  (some (fn [edge]
          (when (= :projects-to (:kg-edge/relation edge))
            (or (:kg-edge/to edge) (:kg-edge/from edge))))
        (concat (:outgoing edges) (:incoming edges))))

;; --- Public API ---------------------------------------------------------------

(defn calculate-task-depth
  "Calculate depth metrics for a single task-id.
   Returns depth map or nil if KG unavailable."
  [task-id]
  (r/rescue nil
            (let [{:keys [outgoing incoming] :as edges} (get-edges-for-task task-id)
                  all-edges   (concat outgoing incoming)
                  edge-count  (count all-edges)
                  by-relation (group-by :kg-edge/relation all-edges)
                  decision-n  (count (mapcat #(get by-relation %) decision-relations))
                  file-n      (count (mapcat #(get by-relation %) file-relations))
                  task-dep-n  (count (mapcat #(get by-relation %) task-dep-relations))
                  cluster-id  (detect-cluster-id edges)
                  score       (log-scale edge-count)]
              {:edge-count     edge-count
               :decision-links decision-n
               :file-links     file-n
               :task-deps      task-dep-n
               :cluster-id     cluster-id
               :depth-score    (/ (Math/round (* score 100.0)) 100.0)
               :indicator      (depth-indicator score cluster-id)})))

(defn enrich-task-list-with-depth
  "Batch-enrich a vector of slim task maps with :depth.
   Bounded to max-tasks-for-depth. Returns tasks unchanged if KG unavailable."
  [tasks]
  (r/rescue tasks
            (let [bounded (take max-tasks-for-depth tasks)
                  rest-tasks (drop max-tasks-for-depth tasks)]
              (into
               (mapv (fn [task]
                       (if-let [depth (calculate-task-depth (:id task))]
                         (assoc task :depth depth)
                         task))
                     bounded)
               rest-tasks))))

(defn enrich-list-response
  "Parse MCP JSON list response, add :depth per task, re-encode.
   Only called when include_depth is true."
  [response]
  (r/rescue response
            (if (and (map? response)
                     (string? (:text response))
                     (not (:isError response)))
              (let [tasks   (json/read-str (:text response) :key-fn keyword)
                    enriched (if (vector? tasks)
                               (enrich-task-list-with-depth tasks)
                               tasks)]
                (assoc response :text (json/write-str enriched)))
              response)))

(m/=> calculate-task-depth [:=> [:cat :any] [:maybe ks/TaskDepth]])

(m/=> enrich-task-list-with-depth
      [:=> [:cat [:maybe [:sequential :any]]] [:maybe [:sequential :any]]])

;; Any response is accepted and either returned unchanged or with :text
;; re-encoded, so the honest shape is the identity-ish :any -> :any.
(m/=> enrich-list-response [:=> [:cat :any] :any])
