(ns hive-knowledge.forge.belt
  "Forge belt FSM workflow algorithms extracted from hive-mcp.

   This module contains orchestration intelligence for the
   continuous production cycle (Vulcan Mode) that powers automated task
   execution via the Forge Belt FSM. Originally developed for hive-mcp,
   now preserved as knowledge for reference and potential re-implementation.

   Registry keys: :fb/* (q1-q5 for predicates, h1-h7 for handlers,
                         s1-s2 for subscriptions, compile/run/strike/cont)

   Core FSM cycle:
   ::start -> ::smite -> ::survey -> ::spark -> (loop or ::end)

   Phases:
   - smite:  Kill completed/zombie lings
   - survey: Query kanban for todo tasks
   - spark:  Spawn lings up to max_slots

   The FSM is pure: handlers are (resources, data) -> data'.
   Side effects flow through the resources map (territory)."
  (:require [malli.core :as m]
            [malli.util :as mu]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Original implementation: fb42a14~1..fa98b38 src/hive_mcp/workflows/forge_belt.clj

;; =============================================================================
;; Resource Schema — Contract Validation
;; =============================================================================

(def resources-schema
  "Schema contract for the resources map passed to FSM handlers.
   Use validate-resources to check conformance."
  {:ds-conn      {:required false :type :any}
   :directory    {:required true  :type :string}
   :config       {:required true  :type :map
                  :schema {:max-slots  {:required false :type :int}
                           :presets    {:required false :type :vector}
                           :spawn-mode {:required false :type :keyword}
                           :model      {:required false :type :string-or-nil}}}
   :agent-ops    {:required true  :type :map
                  :schema {:kill-fn        {:required true :type :fn}
                           :spawn-fn       {:required true :type :fn}
                           :dispatch-fn    {:required true :type :fn}
                           :wait-ready-fn  {:required true :type :fn}}}
   :kanban-ops   {:required true  :type :map
                  :schema {:list-fn   {:required true :type :fn}
                           :update-fn {:required true :type :fn}}}
   :scope-fn     {:required true  :type :fn}
   :clock-fn     {:required false :type :fn}})

(defn- type-check
  "Check if value matches expected type. Returns true/false."
  [v expected-type]
  (case expected-type
    :any             true
    :string          (string? v)
    :string-or-nil   (or (nil? v) (string? v))
    :int             (int? v)
    :keyword         (keyword? v)
    :map             (map? v)
    :vector          (vector? v)
    :fn              (fn? v)
    false))

(defn validate-resources
  "Validate resources map against schema. Returns Result type:
   {:valid true} or {:valid false :errors [...]}"
  [resources]
  (letfn [(validate-nested [path schema data]
            (reduce (fn [errors [k spec]]
                      (let [v (get data k)
                            {:keys [required type schema]} spec]
                        (cond
                          (and required (nil? v))
                          (conj errors (str "Missing required field: " (conj path k)))

                          (and v (not (type-check v type)))
                          (conj errors (str "Type mismatch at " (conj path k)
                                            ": expected " type ", got " (type v)))

                          (and schema (map? v))
                          (into errors (validate-nested (conj path k) schema v))

                          :else errors)))
                    []
                    schema))]
    (let [errors (validate-nested [] resources-schema resources)]
      (if (empty? errors)
        {:valid true}
        {:valid false :errors errors}))))

;; =============================================================================
;; Dispatch Predicates (pure functions of state data)
;; =============================================================================

;; Registry key: :fb/q1
(defn quenched?
  "Check if the forge belt has been quenched (graceful stop)."
  [data]
  (true? (:quenched? data)))

;; Registry key: :fb/q2
(defn has-tasks?
  "Check if survey found any todo tasks."
  [data]
  (pos? (get-in data [:survey-result :count] 0)))

;; Registry key: :fb/q3
(defn no-tasks?
  "Check if survey found zero todo tasks."
  [data]
  (zero? (get-in data [:survey-result :count] 0)))

;; Registry key: :fb/q4
(defn continuous?
  "Check if the belt should loop back for another cycle."
  [data]
  (true? (:continuous? data)))

;; Registry key: :fb/q5
(defn single-shot?
  "Check if the belt should end after one cycle."
  [data]
  (not (:continuous? data)))

(defn always
  "Trivial predicate. Returns true for any input."
  [_data]
  true)

;; =============================================================================
;; Handlers (pure functions: resources x data -> data')
;;
;; Each handler receives the resources map and the current state data.
;; It returns updated state data. Side effects are performed by the
;; caller (via resources map functions), NOT by handlers directly.
;; Handler results flow through hive-events fx system.
;; =============================================================================

;; Registry key: :fb/h1
(defn handle-start
  "Initialize a forge strike cycle.
   Sets phase marker and validates preconditions."
  [resources data]
  (let [clock-fn (or (:clock-fn resources) #(java.time.Instant/now))]
    (assoc data
           :phase ::smite
           :cycle-start (str (clock-fn))
           :smite-result nil
           :survey-result nil
           :spark-result nil
           :error nil)))

;; Registry key: :fb/h2
(defn handle-smite
  "Kill completed/zombie lings in the current project.

   Uses resources:
     :agent-ops {:kill-fn (fn [directory project-id] -> {:smited [] :failed [] :count N})}
     :scope-fn  (fn [directory] -> project-id)
     :directory  string"
  [resources data]
  (let [{:keys [agent-ops scope-fn directory]} resources
        kill-fn (:kill-fn agent-ops)
        project-id (when (and scope-fn directory) (scope-fn directory))
        result (kill-fn directory project-id)]
    (-> data
        (assoc :phase ::survey
               :smite-result result)
        (update :total-smited + (:count result 0)))))

;; Registry key: :fb/h3
(defn handle-survey
  "Query kanban for todo tasks, ranked by priority.

   Uses resources:
     :kanban-ops {:list-fn (fn [directory] -> {:tasks [] :count N})}
     :directory   string"
  [resources data]
  (let [{:keys [kanban-ops directory]} resources
        list-fn (:list-fn kanban-ops)
        result (list-fn directory)]
    (assoc data
           :phase ::spark
           :survey-result result)))

;; Registry key: :fb/h4
(defn handle-spark
  "Spawn lings up to max_slots for ready tasks.

   Uses resources:
     :agent-ops  {:spawn-fn, :dispatch-fn, :wait-ready-fn}
     :kanban-ops {:update-fn}
     :config     {:max-slots N, :presets [...], :spawn-mode kw, :model string-or-nil}
     :directory   string"
  [resources data]
  (let [{:keys [agent-ops kanban-ops config directory]} resources
        {:keys [spawn-fn dispatch-fn wait-ready-fn]} agent-ops
        {:keys [update-fn]} kanban-ops
        {:keys [max-slots presets spawn-mode model]} config
        tasks (get-in data [:survey-result :tasks] [])
        result (spawn-fn (cond-> {:directory directory
                                  :max-slots (or max-slots 10)
                                  :presets (or presets ["ling" "mcp-first" "saa"])
                                  :tasks tasks
                                  :dispatch-fn dispatch-fn
                                  :wait-ready-fn wait-ready-fn
                                  :update-fn update-fn}
                           spawn-mode (assoc :spawn-mode spawn-mode)
                           model (assoc :model model)))]
    (let [clock-fn (or (:clock-fn resources) #(java.time.Instant/now))]
      (-> data
          (assoc :phase ::cycle-complete
                 :spark-result result
                 :last-strike (str (clock-fn)))
          (update :total-sparked + (:count result 0))
          (update :strike-count (fnil inc 0))))))

;; Registry key: :fb/h5
(defn handle-end
  "Terminal state handler. Returns final summary."
  [_resources {:keys [data]}]
  (select-keys data [:strike-count :total-smited :total-sparked
                     :last-strike :smite-result :survey-result
                     :spark-result :quenched? :continuous?]))

;; Registry key: :fb/h6
(defn handle-halt
  "Halt state for quench. Returns FSM state for potential restart."
  [_resources fsm]
  (-> fsm
      (assoc-in [:data :phase] ::halted)
      (dissoc :fsm)))

;; Registry key: :fb/h7
(defn handle-error
  "Error state handler. Captures error context."
  [_resources {:keys [error data] :as _fsm}]
  (throw (ex-info "Forge belt error"
                  {:phase (:phase data)
                   :data data
                   :error error})))

;; =============================================================================
;; Subscription Handlers (side-effect callbacks for metrics)
;; =============================================================================

;; Registry key: :fb/s1
(defn on-smite-count-change
  "Subscription handler for :total-smited changes.
   Will be wired to hive-events fx dispatch or prometheus."
  [_path _old-value _new-value]
  nil)

;; Registry key: :fb/s2
(defn on-spark-count-change
  "Subscription handler for :total-sparked changes.
   Will be wired to hive-events fx dispatch or prometheus."
  [_path _old-value _new-value]
  nil)

;; =============================================================================
;; FSM Spec (the map)
;; =============================================================================

(def forge-belt-spec
  "hive-events FSM spec for the forge belt cycle.

   State graph:
   ```
   ::start --> ::smite --> ::survey --> ::spark --+
       |                                          |
       +-------- (continuous?) ----------- YES ---+
                                            |
                                            NO --> ::end

   Any state --> ::halt   (when quenched?)
   Any state --> ::error  (on exception)
   ```

   Requires hive.events.fsm namespace for compilation.
   State keywords are namespaced to this ns (e.g., ::smite).
   Special FSM keywords: :fsm/start :fsm/end :fsm/halt :fsm/error"
  {:fsm
   {:hive.events.fsm/start
    {:handler    handle-start
     :dispatches [[:hive.events.fsm/halt quenched?]
                  [::smite    always]]}

    ::smite
    {:handler    handle-smite
     :dispatches [[:hive.events.fsm/halt quenched?]
                  [::survey   always]]}

    ::survey
    {:handler    handle-survey
     :dispatches [[:hive.events.fsm/halt quenched?]
                  [::spark    has-tasks?]
                  [:hive.events.fsm/end  no-tasks?]]}

    ::spark
    {:handler    handle-spark
     :dispatches [[:hive.events.fsm/halt    quenched?]
                  [:hive.events.fsm/start   continuous?]
                  [:hive.events.fsm/end     single-shot?]]}

    :hive.events.fsm/end
    {:handler handle-end}

    :hive.events.fsm/halt
    {:handler handle-halt}

    :hive.events.fsm/error
    {:handler handle-error}}

   :opts
   {:max-trace 100

    :subscriptions
    {[:total-smited]  {:handler on-smite-count-change}
     [:total-sparked] {:handler on-spark-count-change}}

    :pre
    (fn [{:keys [current-state-id] :as fsm} _resources]
      ;; Telemetry: log state entry
      (update-in fsm [:data :trace-log] (fnil conj [])
                 {:state current-state-id
                  :at (str (java.time.Instant/now))
                  :direction :enter}))

    :post
    (fn [{:keys [current-state-id] :as fsm} _resources]
      ;; Telemetry: log state exit
      (update-in fsm [:data :trace-log] (fnil conj [])
                 {:state current-state-id
                  :at (str (java.time.Instant/now))
                  :direction :exit}))}})

;; =============================================================================
;; Compilation & Execution API
;; =============================================================================

;; Registry key: :fb/compile
(defn compile-belt
  "Compile the forge belt FSM spec. Call once, reuse the compiled FSM.
   Resolves hive.events.fsm/compile at runtime via requiring-resolve."
  []
  (if-let [fsm-compile (requiring-resolve 'hive.events.fsm/compile)]
    (fsm-compile forge-belt-spec)
    {:error :not-implemented
     :message "compile-belt requires hive.events.fsm namespace on classpath"
     :spec forge-belt-spec}))

;; Registry key: :fb/run
(defn run-belt
  "Execute a compiled forge belt FSM.

   Args:
     compiled-fsm -- Result of compile-belt
     resources    -- Map of side-effect functions and config
     opts         -- Optional: {:continuous? bool, :quenched? bool}

   Returns:
     Result type: {:error ...} or {:success true :data ...}

   Validates resources schema before execution.

   Example:
   ```clojure
   (def belt (compile-belt))
   (run-belt belt
            {:ds-conn      @(ds/get-conn)
             :directory    \"/home/user/project\"
             :config       {:max-slots 5 :presets [\"ling\" \"mcp-first\" \"saa\"]}
             :agent-ops    {:kill-fn smite-impl! :spawn-fn spark-impl!
                           :dispatch-fn dispatch-impl! :wait-ready-fn wait-impl!}
             :kanban-ops   {:list-fn survey-impl! :update-fn kanban-update-impl!}
             :scope-fn     scope/get-current-project-id
             :clock-fn     #(java.time.Instant/now)}
            {:continuous? false})
   ```"
  ([compiled-fsm resources]
   (run-belt compiled-fsm resources {}))
  ([compiled-fsm resources opts]
   ;; Validate resources first
   (let [validation (validate-resources resources)]
     (if-not (:valid validation)
       {:error :invalid-resources
        :message "Resources map failed schema validation"
        :validation-errors (:errors validation)}
       (if-let [fsm-run (requiring-resolve 'hive.events.fsm/run)]
         (fsm-run compiled-fsm resources
                  {:data (merge {:quenched? false
                                 :continuous? false
                                 :strike-count 0
                                 :total-smited 0
                                 :total-sparked 0}
                                opts)})
         {:error :not-implemented
          :message "run-belt requires hive.events.fsm namespace on classpath"
          :resources resources
          :opts opts})))))

;; Registry key: :fb/strike
(defn run-single-strike
  "Convenience: compile and run a single forge strike cycle."
  [resources]
  (run-belt (compile-belt) resources {:continuous? false}))

;; Registry key: :fb/cont
(defn run-continuous-belt
  "Convenience: compile and run continuous forge belt (loops until quenched or no tasks)."
  [resources]
  (run-belt (compile-belt) resources {:continuous? true}))

;; =============================================================================
;; Contracts (malli). `resources-schema` above is the belt's own validation
;; format; these restate it as malli so the handlers can be instrumented and
;; their inputs generated (port fns as function schemas generate stubs).
;; =============================================================================

(def KillResult
  "What :kill-fn answers (see handle-smite)."
  [:map [:smited {:optional true} [:sequential :any]]
   [:failed {:optional true} [:sequential :any]]
   [:count {:optional true} :int]])

(def SurveyResult
  "What :list-fn answers (see handle-survey)."
  [:map [:tasks {:optional true} [:sequential {:gen/max 3} [:map-of :keyword :string]]]
   [:count {:optional true} :int]])

(def SpawnResult
  "What :spawn-fn answers (see handle-spark)."
  [:map [:spawned {:optional true} [:sequential :any]]
   [:failed {:optional true} [:sequential :any]]
   [:count {:optional true} :int]])

(def Resources
  "The resources map the handlers read, as malli. Every key optional here:
   each handler reads only its own keys (validate-resources enforces the rest)."
  [:map
   [:directory {:optional true} [:maybe :string]]
   [:config {:optional true}
    [:map [:max-slots {:optional true} [:maybe :int]]
     [:presets {:optional true} [:maybe [:vector :string]]]
     [:spawn-mode {:optional true} [:maybe :keyword]]
     [:model {:optional true} [:maybe :string]]]]
   [:agent-ops {:optional true}
    [:map
     [:kill-fn {:optional true} [:=> [:cat [:maybe :string] [:maybe :string]] KillResult]]
     [:spawn-fn {:optional true} [:=> [:cat :map] SpawnResult]]
     [:dispatch-fn {:optional true} ifn?]
     [:wait-ready-fn {:optional true} ifn?]]]
   [:kanban-ops {:optional true}
    [:map
     [:list-fn {:optional true} [:=> [:cat [:maybe :string]] SurveyResult]]
     [:update-fn {:optional true} ifn?]]]
   [:scope-fn {:optional true} [:=> [:cat :string] :string]]
   [:clock-fn {:optional true} [:=> [:cat] :string]]])

(def ^:private Data
  "FSM state data. Open: the handlers carry every key through. The flags are
   read with true?/not, so any value is in their domain. :survey-result is
   read with get-in and a default of 0: a non-map reads as 0 tasks, a map's
   :count, when present, is compared with pos?/zero? so it must be a number."
  [:map
   [:quenched? {:optional true} [:any {:gen/elements [true false nil]}]]
   [:continuous? {:optional true} [:any {:gen/elements [true false nil]}]]
   [:survey-result {:optional true}
    [:or [:map [:count {:optional true} :int]]
     [:fn {:gen/elements [nil :x "s"]} #(not (map? %))]]]])

(def ^:private Counters
  "The running totals run-belt seeds at 0 and the handlers only grow."
  [:map [:total-smited nat-int?] [:total-sparked nat-int?] [:strike-count {:optional true} [:maybe nat-int?]]])

(def ^:private Validation
  [:or [:map [:valid [:= true]]]
   [:map [:valid [:= false]] [:errors [:vector {:min 1} :string]]]])

(def ^:private EndSummary
  [:map {:closed true}
   [:strike-count {:optional true} :any] [:total-smited {:optional true} :any]
   [:total-sparked {:optional true} :any] [:last-strike {:optional true} :any]
   [:smite-result {:optional true} :any] [:survey-result {:optional true} :any]
   [:spark-result {:optional true} :any] [:quenched? {:optional true} :any]
   [:continuous? {:optional true} :any]])

(def ^:private CompiledFsm
  [:map [:fsm :map] [:opts {:optional true} :map]])

(def ^:private BeltOutcome
  "What run-belt answers: an error map, the FSM halted with its state for a
   resume (quench), or the end-state summary."
  [:or
   [:map [:error [:enum :invalid-resources :not-implemented]] [:message :string]]
   [:map [:data :map]]
   [:map [:strike-count :int] [:total-smited :int] [:total-sparked :int]]])

(def ^:private SmiteResources
  (mu/merge Resources [:map [:agent-ops [:map [:kill-fn [:=> [:cat [:maybe :string] [:maybe :string]] KillResult]]]]]))

(def ^:private SurveyResources
  (mu/merge Resources [:map [:kanban-ops [:map [:list-fn [:=> [:cat [:maybe :string]] SurveyResult]]]]]))

(def ^:private SparkResources
  (mu/merge Resources [:map [:agent-ops [:map [:spawn-fn [:=> [:cat :map] SpawnResult]]]]]))

(def ^:private CountedData (mu/merge Data Counters))

(m/=> validate-resources [:=> [:cat [:maybe :map]] Validation])
(m/=> quenched? [:=> [:cat [:maybe Data]] :boolean])
(m/=> has-tasks? [:=> [:cat [:maybe Data]] :boolean])
(m/=> no-tasks? [:=> [:cat [:maybe Data]] :boolean])
(m/=> continuous? [:=> [:cat [:maybe Data]] :boolean])
(m/=> single-shot? [:=> [:cat [:maybe Data]] :boolean])
(m/=> always [:=> [:cat [:maybe Data]] [:= true]])
(m/=> handle-start [:=> [:cat Resources Data]
                    [:map [:phase [:= ::smite]] [:cycle-start :string]
                     [:smite-result :nil] [:survey-result :nil] [:spark-result :nil] [:error :nil]]])
(m/=> handle-smite [:=> [:cat SmiteResources CountedData]
                    [:map [:phase [:= ::survey]] [:smite-result KillResult] [:total-smited :int]]])
(m/=> handle-survey [:=> [:cat SurveyResources Data]
                     [:map [:phase [:= ::spark]] [:survey-result SurveyResult]]])
(m/=> handle-spark [:=> [:cat SparkResources CountedData]
                    [:map [:phase [:= ::cycle-complete]] [:spark-result SpawnResult]
                     [:last-strike :string] [:total-sparked :int] [:strike-count :int]]])
(m/=> handle-end [:=> [:cat [:maybe :map] [:map [:data {:optional true} [:maybe :map]]]] EndSummary])
(m/=> handle-halt [:=> [:cat [:maybe :map] [:map [:data {:optional true} [:maybe :map]]]]
                   [:map [:data [:map [:phase [:= ::halted]]]]]])
(m/=> on-smite-count-change [:=> [:cat [:vector :keyword] [:maybe :int] [:maybe :int]] :nil])
(m/=> on-spark-count-change [:=> [:cat [:vector :keyword] [:maybe :int] [:maybe :int]] :nil])
(m/=> compile-belt [:=> [:cat] [:or CompiledFsm
                                [:map [:error [:= :not-implemented]] [:message :string] [:spec :map]]]])
(m/=> run-belt [:function
                [:=> [:cat [:maybe :map] [:maybe :map]] BeltOutcome]
                [:=> [:cat [:maybe :map] [:maybe :map] [:maybe Data]] BeltOutcome]])
(m/=> run-single-strike [:=> [:cat [:maybe :map]] BeltOutcome])
(m/=> run-continuous-belt [:=> [:cat [:maybe :map]] BeltOutcome])

(comment
  ;; Example resources map structure:
  (def example-resources
    {:ds-conn      nil  ;; DataScript connection
     :directory    "/home/user/project"
     :config       {:max-slots 5
                    :presets ["ling" "mcp-first" "saa"]
                    :spawn-mode :headless
                    :model nil}
     :agent-ops    {:kill-fn (fn [_dir _proj] {:smited [] :failed [] :count 0})
                    :spawn-fn (fn [_opts] {:spawned [] :failed [] :count 0})
                    :dispatch-fn (fn [_id _task] true)
                    :wait-ready-fn (fn [_id] true)}
     :kanban-ops   {:list-fn (fn [_dir] {:tasks [] :count 0})
                    :update-fn (fn [_task-id _status] true)}
     :scope-fn     (fn [_dir] "project-id")
     :clock-fn     #(java.time.Instant/now)})

  ;; FSM state data evolution:
  (def initial-data
    {:quenched? false
     :continuous? false
     :strike-count 0
     :total-smited 0
     :total-sparked 0})

  ;; After ::start -> ::smite:
  (handle-start example-resources initial-data))
  ;; => {:phase ::smite
  ;;     :cycle-start "2026-02-12T..."
  ;;     :smite-result nil
  ;;     :survey-result nil
  ;;     :spark-result nil
  ;;     :error nil
  ;;     :quenched? false
  ;;     :continuous? false
  ;;     :strike-count 0
  ;;     :total-smited 0
  ;;     :total-sparked 0}

