(ns hive-knowledge.scheduler.multi-front
  "Multi-front coordinator: detect parallelizable kanban fronts,
   spawn one vterm ling per front, monitor milestone completion.

   Architecture (3-tier):
   - Tier 1: This coordinator — detects fronts, spawns lings, tracks milestones
   - Tier 2: Vterm lings — each owns a front, uses Task subagents internally
   - Tier 3: Task subagents and ling-waves, spawned by lings for parallel sub-work

   Lives in hive-knowledge (not hive-mcp core) because it's a scheduling
   strategy built on top of core primitives, not a core primitive itself.

   Usage:
     (start-multi-front! {:directory \"/home/alice/PP/hive\" :max-fronts 4})
     (multi-front-status)
     (stop-multi-front!)"
  (:require [hive-knowledge.host.swarm :as ready]
            [hive-knowledge.host.swarm :as hivemind]
            [hive-knowledge.host.swarm :as channel]
            [clojure.core.async :as async :refer [go-loop <!]]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-dsl.result :as result]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; State
;; =============================================================================

(defonce coordinator-state
  (atom {:active     false
         :fronts     {}        ; {front-id -> {:agent-id :task-ids :parallel? :status :size}}
         :directory  nil
         :started-at nil
         :opts       {}}))

(defonce ^:private event-channel (atom nil))

;; =============================================================================
;; Front Detection (Pure)
;; =============================================================================

(def ^:private default-prefix-rules
  "Default prefix-based front detection rules.
   Each entry: [regex-pattern front-id]."
  [[#"(?i)^k8s"                                :k8s]
   [#"(?i)^gc-fix"                             :gc-fix]
   [#"(?i)^cljel"                              :cljel]
   [#"(?i)^fsm-agentic|^headless"              :agent-backends]
   [#"(?i)^compiler"                           :compiler]
   [#"(?i)^fix|^bug"                           :bugfix]
   [#"(?i)^port "                              :migration]])

(def KanbanTask
  "A kanban task row as the survey port returns it."
  [:map
   [:id :string]
   [:title [:maybe :string]]
   [:description {:optional true} [:maybe :string]]
   [:status {:optional true} :keyword]])

(def Front
  "One parallelizable front: a group of tasks plus its execution shape."
  [:map {:closed true}
   [:front-id :keyword]
   [:tasks [:vector KanbanTask]]
   [:size [:int {:min 0}]]
   [:parallel? :boolean]
   [:task-ids [:vector :string]]])

(defn- classify-task
  "Classify a single task title into a front-id using prefix rules."
  [title rules]
  (or (some (fn [[pattern front-id]]
              (when (re-find pattern (or title "")) front-id))
            rules)
      :misc))

(defn- has-numbered-tasks?
  "True if front contains sequentially-numbered tasks (e.g. k8s-1:, k8s-2:)."
  [tasks]
  (> (count (filter #(re-find #"-\d+:" (or (:title %) "")) tasks)) 1))

(defn detect-fronts
  "Group kanban tasks into parallelizable fronts.

   Strategy:
   1. Prefix-based grouping via configurable rules
   2. Sequential detection: fronts with numbered tasks are ordered
   3. Remaining tasks grouped as :misc

   Returns: [{:front-id kw :tasks vec :parallel? bool :size int :task-ids vec}]
   Sorted by size descending (largest fronts first)."
  [tasks & {:keys [rules] :or {rules default-prefix-rules}}]
  (let [grouped (group-by #(classify-task (:title %) rules) tasks)
        fronts  (mapv (fn [[front-id front-tasks]]
                        (let [sequential? (has-numbered-tasks? front-tasks)
                              sorted      (if sequential?
                                            (sort-by (fn [t]
                                                       (if-let [m (re-find #"-(\d+):" (:title t))]
                                                         (parse-long (second m))
                                                         999))
                                                     front-tasks)
                                            front-tasks)]
                          {:front-id  front-id
                           :tasks     (vec sorted)
                           :size      (count front-tasks)
                           :parallel? (not sequential?)
                           :task-ids  (mapv :id sorted)}))
                      grouped)]
    (vec (sort-by (comp - :size) fronts))))

(m/=> detect-fronts [:function
                     [:=> [:cat [:sequential KanbanTask]] [:vector Front]]
                     [:=> [:cat [:sequential KanbanTask] [:* [:cat :keyword :any]]] [:vector Front]]])

;; =============================================================================
;; Prompt Builder (Pure)
;; =============================================================================

(defn build-front-prompt
  "Build the dispatch prompt for a ling assigned to a front."
  [{:keys [front-id tasks parallel? size]} & {:keys [cwd]}]
  (let [task-section (str/join
                      "\n"
                      (map-indexed
                       (fn [i task]
                         (str (inc i) ". **" (:title task) "**"
                              (when-let [id (:id task)]
                                (str " (kanban: " id ")"))
                              (when-let [desc (:description task)]
                                (str "\n   " desc))))
                       tasks))]
    (str "# Front: " (name front-id) " (" size " tasks)\n\n"
         "## Your Tasks\n" task-section "\n\n"
         "## Workflow\n"
         (if parallel?
           (str "These tasks are **independent** — work on them in any order.\n"
                "For each task:\n")
           (str "These tasks are **sequential** — work on them in order (1, 2, 3...).\n"
                "For each task:\n"))
         "1. Use `mcp__hive__kanban update` to move task to `inprogress`\n"
         "2. Explore the codebase to understand the current state\n"
         "3. Plan your approach (use Agent tool with Plan subagent for complex tasks)\n"
         "4. Implement the changes\n"
         "5. Test/verify your changes\n"
         "6. Use `mcp__hive__kanban update` to move task to `done`\n\n"
         "## Completion\n"
         "When ALL tasks in this front are done, run:\n"
         "```\n"
         "mcp__hive__session complete\n"
         "```\n"
         "This will crystallize your work and signal completion.\n\n"
         (when cwd (str "Working directory: " cwd "\n"))
         "IMPORTANT: Do NOT spawn other lings. Work directly or use Task subagents.\n")))

(m/=> build-front-prompt [:function
                          [:=> [:cat Front] :string]
                          [:=> [:cat Front [:* [:cat :keyword :any]]] :string]])

;; =============================================================================
;; Spawn Engine
;; =============================================================================

(defn- spawn-one-front!
  "Spawn and dispatch a single vterm ling for a front.
   Returns {:front-id :agent-id :spawned bool :dispatched bool}."
  [{:keys [front-id tasks parallel? size]} cwd presets]
  (let [agent-name (str "front-" (name front-id) "-" (System/currentTimeMillis))
        prompt     (build-front-prompt {:front-id front-id :tasks tasks
                                        :parallel? parallel? :size size}
                                       :cwd cwd)]
    (try
      (let [_spawn-result ((requiring-resolve 'hive-mcp.tools.agent.spawn/handle-spawn)
                          {:type       "ling"
                           :name       agent-name
                           :cwd        cwd
                           :presets    presets
                           :spawn_mode "vterm"})
            ready        (ready/wait-for-ling-ready agent-name :vterm)]
        (if (or (:ready? ready) (:slave ready))
          (let [dispatch-result ((requiring-resolve 'hive-mcp.tools.agent.dispatch/handle-dispatch)
                                 {:agent_id agent-name
                                  :prompt   prompt})]
            (log/info "MULTI-FRONT: spawned+dispatched" front-id "→" agent-name
                      "(" size "tasks," (if parallel? "parallel" "sequential") ")")
            {:front-id   front-id
             :agent-id   agent-name
             :spawned    true
             :dispatched (not (:isError dispatch-result))
             :task-count size})
          (do
            (log/warn "MULTI-FRONT: readiness timeout for" front-id agent-name)
            {:front-id front-id :agent-id agent-name
             :spawned false :error "readiness timeout"})))
      (catch Exception e
        (log/error "MULTI-FRONT: spawn failed for" front-id (.getMessage e))
        {:front-id front-id :agent-id agent-name
         :spawned false :error (.getMessage e)}))))

(defn- spawn-fronts!
  "Spawn vterm lings for selected fronts. Sequential to avoid Emacs contention."
  [fronts cwd presets]
  (let [results (doall (mapv #(spawn-one-front! % cwd presets) fronts))]
    {:results results
     :spawned (count (filter :spawned results))
     :failed  (count (remove :spawned results))}))

;; =============================================================================
;; Milestone Detection
;; =============================================================================

(defn front-completion-status
  "Check completion status of a front.
   Returns {:front-id kw :complete? bool :done int :total int :remaining vec}."
  [front-id task-ids directory]
  (let [kanban-result   ((requiring-resolve 'hive-mcp.tools.consolidated.workflow.forge-ops/survey) {:directory directory :task_ids task-ids})
        remaining-tasks (:tasks kanban-result)
        remaining-ids   (set (map :id remaining-tasks))
        done-ids        (remove remaining-ids task-ids)]
    {:front-id  front-id
     :complete? (empty? remaining-tasks)
     :done      (count done-ids)
     :total     (count task-ids)
     :remaining (mapv :title remaining-tasks)}))

(defn- check-milestones!
  "Check all fronts for milestone completion. Shouts when a front completes."
  []
  (let [{:keys [fronts directory active]} @coordinator-state]
    (when active
      (doseq [[front-id fdata] fronts
              :when (= :running (:status fdata))]
        (let [status (front-completion-status front-id (:task-ids fdata) directory)]
          (when (:complete? status)
            (log/info "MILESTONE: front" front-id "completed all" (:total status) "tasks!")
            (swap! coordinator-state assoc-in [:fronts front-id :status] :completed)
            (hivemind/shout! "coordinator" :progress
                             {:task (str "Front " (name front-id) " milestone")
                              :message (str "Front " (name front-id) " completed "
                                            (:total status) "/" (:total status) " tasks")}))))

      ;; Check if ALL fronts are done
      (let [updated-fronts (:fronts @coordinator-state)
            all-done? (every? #(= :completed (:status (val %)))
                              (filter #(not= :failed (:status (val %))) updated-fronts))]
        (when all-done?
          (log/info "MULTI-FRONT: ALL FRONTS COMPLETE!")
          (hivemind/shout! "coordinator" :completed
                           {:task "Multi-front coordination"
                            :message (str "All " (count updated-fronts) " fronts complete.")})
          (swap! coordinator-state assoc :active false))))))

;; =============================================================================
;; Event Listener
;; =============================================================================

(defn- start-event-listener!
  "Start a go-loop listening for ling completion events to trigger milestone checks."
  []
  (let [ch (channel/subscribe! :hivemind-completed)]
    (reset! event-channel ch)
    (go-loop []
      (when-let [_event (<! ch)]
        (when (:active @coordinator-state)
          (result/rescue nil (check-milestones!)))
        (recur)))
    (log/info "MULTI-FRONT: event listener started")))

(defn- stop-event-listener!
  "Stop the event listener."
  []
  (when-let [ch @event-channel]
    (result/try-effect* :multi-front/unsubscribe-failed
                        (channel/unsubscribe! :hivemind-completed ch))
    (reset! event-channel nil)
    (log/info "MULTI-FRONT: event listener stopped")))

;; =============================================================================
;; Lifecycle
;; =============================================================================

(defn start-multi-front!
  "Start multi-front coordination.

   Detects fronts from kanban, spawns one vterm ling per front,
   monitors milestone completion via hivemind events.

   Options:
   - :directory — project root (default: /home/alice/PP/hive)
   - :max-fronts — max concurrent fronts (default: 4)
   - :presets — ling presets (default: [\"ling\" \"mcp-first\"])
   - :front-filter — optional set of front-ids to include
   - :rules — custom prefix detection rules
   - :dry-run? — plan without spawning"
  [{:keys [directory max-fronts presets front-filter rules dry-run?]
    :or   {directory  "/home/alice/PP/hive"
           max-fronts 4
           presets    ["ling" "mcp-first"]}}]
  (when (:active @coordinator-state)
    (throw (ex-info "Multi-front already active"
                    {:fronts (keys (:fronts @coordinator-state))})))

  (let [tasks      (:tasks ((requiring-resolve 'hive-mcp.tools.consolidated.workflow.forge-ops/survey) {:directory directory}))
        all-fronts (detect-fronts tasks :rules (or rules default-prefix-rules))
        selected   (cond->> all-fronts
                     front-filter (filter #(contains? (set front-filter) (:front-id %)))
                     true         (take max-fronts)
                     true         vec)]
    (if dry-run?
      {:fronts       (mapv #(dissoc % :tasks) selected)
       :total-fronts (count all-fronts)
       :selected     (count selected)
       :total-tasks  (reduce + (map :size selected))}

      (let [spawn-results  (spawn-fronts! selected directory presets)
            front-registry (into {}
                                 (map (fn [front result]
                                        [(:front-id front)
                                         {:agent-id  (:agent-id result)
                                          :task-ids  (:task-ids front)
                                          :parallel? (:parallel? front)
                                          :size      (:size front)
                                          :status    (if (:spawned result) :running :failed)}])
                                      selected (:results spawn-results)))]

        (reset! coordinator-state
                {:active     true
                 :fronts     front-registry
                 :directory  directory
                 :started-at (System/currentTimeMillis)
                 :opts       {:max-fronts max-fronts :presets presets}})

        (start-event-listener!)

        (hivemind/shout! "coordinator" :started
                         {:task    "Multi-front coordination"
                          :message (str (:spawned spawn-results) " fronts launched: "
                                        (str/join ", " (map name (keys front-registry))))})

        {:started       true
         :fronts        (count front-registry)
         :running       (count (filter #(= :running (:status (val %))) front-registry))
         :failed        (count (filter #(= :failed (:status (val %))) front-registry))
         :spawn-results spawn-results}))))

(defn multi-front-status
  "Get current multi-front coordination status with per-front milestone progress."
  []
  (let [{:keys [active fronts directory started-at]} @coordinator-state]
    (if-not active
      {:active false}
      (let [front-statuses (into {}
                                 (map (fn [[fid fdata]]
                                        [fid (merge fdata
                                                    (front-completion-status
                                                     fid (:task-ids fdata) directory))])
                                      fronts))
            completed (count (filter :complete? (vals front-statuses)))
            total     (count front-statuses)]
        {:active        true
         :fronts        front-statuses
         :all-complete? (= completed total)
         :elapsed-ms    (- (System/currentTimeMillis) started-at)
         :summary       {:total-fronts total
                         :completed    completed
                         :running      (- total completed)}}))))

(defn stop-multi-front!
  "Stop multi-front coordination and return final status."
  []
  (let [status (multi-front-status)]
    (stop-event-listener!)
    (swap! coordinator-state assoc :active false)
    (hivemind/shout! "coordinator" :completed
                     {:task    "Multi-front coordination"
                      :message (str "Stopped. " (get-in status [:summary :completed])
                                    "/" (get-in status [:summary :total-fronts]) " fronts done.")})
    status))

;; =============================================================================
;; REPL Usage
;; =============================================================================

(comment
  ;; Dry run — see what fronts would be spawned:
  (start-multi-front! {:directory "/home/alice/PP/hive" :max-fronts 4 :dry-run? true})

  ;; Launch 4 vterm lings for top 4 fronts:
  (start-multi-front! {:directory "/home/alice/PP/hive" :max-fronts 4})

  ;; Launch specific fronts only:
  (start-multi-front! {:directory "/home/alice/PP/hive"
                       :front-filter #{:cljel :bugfix}})

  ;; Check progress:
  (multi-front-status)

  ;; Stop:
  (stop-multi-front!)

  ;; Just detect fronts (no spawn):
  (detect-fronts (:tasks (forge-ops/survey {:directory "/home/alice/PP/hive"}))))
