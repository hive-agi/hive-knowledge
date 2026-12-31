;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.kanban.enrichment
  "Edge creation strategies per kanban lifecycle phase.
   Creates KG edges when tasks are created, moved, or completed.

   Lifecycle phases:
   - create: link task → recent decisions/conventions via keyword overlap
   - move(doing): link task → session co-accessed entries
   - move(review): link task → provenance entries from active period
   - done: preserve KG edges to done-archive before Chroma deletion

   All functions are non-fatal (wrapped in rescue). Idempotent via find-edge."
  (:require [clojure.set]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [taoensso.timbre :as log]
            [malli.core :as m]
            [hive-knowledge.kanban.schemas :as ks]
            [hive-knowledge.kanban.read :as kanban-read]
            [hive-knowledge.host.degrade :as degrade]))

;; --- Infrastructure -----------------------------------------------------------

(defn- resolve-api!
  "Resolve a symbol via requiring-resolve. Returns Result."
  [sym]
  (if-let [v (r/guard Exception nil (requiring-resolve sym))]
    (r/ok v)
    (r/err :kanban/dependency-unavailable {:symbol sym})))

;; --- Domain Constants ---------------------------------------------------------

(def ^:private max-concept-links
  "Max decision/convention edges per task creation."
  5)

(def ^:private max-co-access-links
  "Max co-access edges per task move."
  10)

(def ^:private max-provenance-links
  "Max provenance/applies-to edges per review transition."
  10)

(def ^:private min-overlap-score
  "Minimum keyword overlap score to create an :implements edge."
  0.15)

;; --- Pure Helpers -------------------------------------------------------------

(defn- tokenize
  "Tokenize a string into lowercase word tokens (>= 3 chars)."
  [s]
  (when (and s (string? s))
    (->> (str/split (str/lower-case s) #"[\s\-_/.:,;!?()]+")
         (filter #(>= (count %) 3))
         set)))

(defn- keyword-overlap-score
  "Jaccard-style overlap between two token sets."
  [tokens-a tokens-b]
  (if (or (empty? tokens-a) (empty? tokens-b))
    0.0
    (let [intersection (count (clojure.set/intersection tokens-a tokens-b))
          union        (count (clojure.set/union tokens-a tokens-b))]
      (if (zero? union) 0.0 (double (/ intersection union))))))

;; --- Edge Creation (idempotent) -----------------------------------------------

(defn- add-kg-edge!
  "Idempotent edge creation: find-edge before add-edge!.
   Returns edge-id or nil."
  [from to relation opts]
  (when-let [find-edge (:ok (resolve-api! 'hive-mcp.knowledge-graph.edges/find-edge))]
    (when-not (find-edge from to relation)
      (when-let [add-edge! (:ok (resolve-api! 'hive-mcp.knowledge-graph.edges/add-edge!))]
        (add-edge! (merge {:from from :to to :relation relation} opts))))))

;; --- enrich-on-create! --------------------------------------------------------

(defn- query-recent-decisions
  "Query recent decisions/conventions for a project scope."
  [scope]
  (if-let [query-fn (:ok (resolve-api! 'hive-mcp.vectordb.facade/query-entries))]
    (concat
     (r/rescue [] (query-fn :type "decision" :project-id scope :limit 20))
     (r/rescue [] (query-fn :type "convention" :project-id scope :limit 20)))
    (do (degrade/record! :memory/facade) [])))

(defn enrich-on-create!
  "Create :implements edges from task to relevant decisions/conventions.
   Keyword overlap scoring. Max 5 edges, confidence 0.5, source :inferred.
   Skips if edges already exist (plan-to-kanban may have created them)."
  [task-id title scope]
  (r/rescue nil
            (let [title-tokens (tokenize title)]
              (when (seq title-tokens)
                (let [entries (query-recent-decisions scope)
                      scored  (->> entries
                                   (keep (fn [entry]
                                           (let [content-str (str (or (:content entry) "")
                                                                  " "
                                                                  (str/join " " (or (:tags entry) [])))
                                                 entry-tokens (tokenize content-str)
                                                 score (keyword-overlap-score title-tokens entry-tokens)]
                                             (when (> score min-overlap-score)
                                               {:id (:id entry) :score score}))))
                                   (sort-by :score >)
                                   (take max-concept-links))
                      created (doall
                               (keep (fn [{:keys [id]}]
                                       (add-kg-edge! task-id id :implements
                                                     {:scope scope
                                                      :confidence 0.5
                                                      :source-type :inferred
                                                      :created-by "system:kanban-enrichment"}))
                                     scored))]
                  (when (seq created)
                    (log/info "kanban-enrichment: created" (count created) ":implements edges for task" task-id))
                  {:edges-created (count created)})))))

;; --- enrich-on-move! ----------------------------------------------------------

(defn- get-session-recall-ids
  "Get entry IDs from the recall buffer (session co-accessed entries)."
  []
  (when-let [get-recalls (:ok (resolve-api! 'hive-mcp.crystal.recall/get-buffered-recalls))]
    (keys (get-recalls))))

(defn- query-provenance-entries
  "Query provenance entries for scope."
  [scope]
  (when-let [query-fn (:ok (resolve-api! 'hive-mcp.vectordb.facade/query-entries))]
    (r/rescue [] (query-fn :type "note" :project-id scope :limit 30
                           :tags ["provenance"]))))

(defn enrich-on-move!
  "Create edges based on status transition.
   - doing: :co-accessed edges to session recall buffer entries
   - review: :applies-to edges to provenance entries"
  [task-id new-status scope]
  (r/rescue nil
            (case new-status
              "doing"
              (let [recall-ids (take max-co-access-links (get-session-recall-ids))
                    created    (doall
                                (keep (fn [entry-id]
                                        (when (not= entry-id task-id)
                                          (add-kg-edge! task-id entry-id :co-accessed
                                                        {:scope scope
                                                         :confidence 0.4
                                                         :source-type :co-access
                                                         :created-by "system:kanban-enrichment"})))
                                      recall-ids))]
                (when (seq created)
                  (log/info "kanban-enrichment: created" (count created) ":co-accessed edges for task" task-id))
                {:edges-created (count created)})

              "review"
              (let [prov-entries (take max-provenance-links (query-provenance-entries scope))
                    created      (doall
                                  (keep (fn [entry]
                                          (add-kg-edge! task-id (:id entry) :applies-to
                                                        {:scope scope
                                                         :confidence 0.7
                                                         :source-type :inferred
                                                         :created-by "system:kanban-enrichment"}))
                                        prov-entries))]
                (when (seq created)
                  (log/info "kanban-enrichment: created" (count created) ":applies-to edges for task" task-id))
                {:edges-created (count created)})

            ;; Other statuses: no enrichment
              nil)))

;; --- enrich-on-done! ----------------------------------------------------------

(defn- capture-kg-edges
  "Capture all KG edges involving task-id before Chroma deletion.
   Returns {:outgoing [...] :incoming [...]}."
  [task-id]
  (let [get-from (:ok (resolve-api! 'hive-mcp.knowledge-graph.edges/get-edges-from))
        get-to   (:ok (resolve-api! 'hive-mcp.knowledge-graph.edges/get-edges-to))]
    {:outgoing (if get-from (r/rescue [] (get-from task-id)) [])
     :incoming (if get-to   (r/rescue [] (get-to task-id))   [])}))

(defn- kg-relation->task-relation
  "Map KG relation to done-archive task-edge relation.
   Done-archive only supports #{:depends-on :derived-from :supersedes :refines}."
  [kg-relation]
  (case kg-relation
    :depends-on  :depends-on
    :derived-from :derived-from
    :supersedes  :supersedes
    :refines     :refines
    :implements  :derived-from   ;; best-fit mapping
    :applies-to  :derived-from   ;; best-fit mapping
    nil))

(defn- preserve-edges-to-archive!
  "Copy KG edges to done-archive task-edges.
   Only preserves edges that map to valid task-edge relations."
  [task-id captured-edges]
  (when-let [add-task-edge! (:ok (resolve-api! 'hive-knowledge.done-archive/archive-task-edge!))]
    (let [all-edges (concat (:outgoing captured-edges) (:incoming captured-edges))
          results   (doall
                     (keep (fn [edge]
                             (let [from (:kg-edge/from edge)
                                   to   (:kg-edge/to edge)
                                   rel  (kg-relation->task-relation (:kg-edge/relation edge))]
                               (when rel
                                 (let [res (r/rescue nil
                                                     (add-task-edge!
                                                      {:from       from
                                                       :to         to
                                                       :relation   rel
                                                       :confidence (or (:kg-edge/confidence edge) 1.0)
                                                       :created-by "system:kanban-enrichment"}))]
                                   (when (:created res) res)))))
                           all-edges))]
      (when (seq results)
        (log/info "kanban-enrichment: preserved" (count results) "edges to done-archive for task" task-id))
      {:edges-preserved (count results)})))

(defn capture-pre-done!
  "Pre-capture step: grab entry + KG edges BEFORE original handler deletes from Chroma.
   Returns captured data map for use in enrich-on-done!."
  [task-id]
  (r/rescue nil
            (let [entry    (kanban-read/task-entry task-id)
                  kg-edges (capture-kg-edges task-id)]
              {:task-id  task-id
               :entry    entry
               :kg-edges kg-edges})))

(defn enrich-on-done!
  "Post-done enrichment: preserve KG edges + final co-access sweep.
   Called AFTER original handler has deleted from Chroma."
  [captured-data]
  (r/rescue nil
            (let [{:keys [task-id kg-edges]} captured-data]
            ;; 1. Preserve edges to done-archive
              (preserve-edges-to-archive! task-id kg-edges)
            ;; 2. Final co-access sweep from recall buffer
              (let [recall-ids (take max-co-access-links (get-session-recall-ids))
                    created    (doall
                                (keep (fn [entry-id]
                                        (when (not= entry-id task-id)
                                          (add-kg-edge! task-id entry-id :co-accessed
                                                        {:confidence 0.3
                                                         :source-type :co-access
                                                         :created-by "system:kanban-done"})))
                                      recall-ids))]
                {:edges-preserved (count (concat (:outgoing kg-edges) (:incoming kg-edges)))
                 :final-co-access (count created)}))))

(m/=> enrich-on-create! [:=> [:cat :any :any :any] ks/EdgesCreated])

(m/=> enrich-on-move! [:=> [:cat :any :any :any] ks/EdgesCreated])

(m/=> capture-pre-done!
      [:=> [:cat :any]
       [:maybe [:map [:task-id :any] [:entry :any] [:kg-edges ks/KgEdges]]]])

(m/=> enrich-on-done!
      [:=> [:cat [:maybe :map]]
       [:maybe [:map [:edges-preserved nat-int?] [:final-co-access nat-int?]]]])
