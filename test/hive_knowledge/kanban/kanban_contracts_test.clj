(ns hive-knowledge.kanban.kanban-contracts-test
  "Trifecta facets + contract-coverage gate for the kanban port surface:
   domain, epic, milestone, depth, history, enrichment, fetch, lifecycle and
   the context-for-task pipeline (types, scoring, adapters, events.pipeline,
   use-cases.gather and the facade).

   Property + mutation facets are synthesized from the m/=> schemas with
   `deftrifecta-from-schema`; each :rel is written from the docstring. The
   effectful entry points (late-bound KG/Chroma reads) are exercised under
   malli instrumentation against stub ports, so a contract that drifts from the
   real shape fails here rather than in the coordinator. The last test is the
   contract-coverage gate over src/hive_knowledge/kanban."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-schemas.coverage :as cov]
            [hive-schemas.test :as hst]
            [hive-knowledge.kanban.context-for-task :as cft]
            [hive-knowledge.kanban.context-for-task.adapters :as adapters]
            [hive-knowledge.kanban.context-for-task.events.pipeline :as pipeline]
            [hive-knowledge.kanban.context-for-task.ports :as p]
            [hive-knowledge.kanban.context-for-task.scoring :as scoring]
            [hive-knowledge.kanban.context-for-task.types :as t]
            [hive-knowledge.kanban.context-for-task.use-cases.gather :as gather]
            [hive-knowledge.kanban.depth :as depth]
            [hive-knowledge.kanban.domain :as domain]
            [hive-knowledge.kanban.enrichment :as enrichment]
            [hive-knowledge.kanban.epic :as epic]
            [hive-knowledge.kanban.fetch :as fetch]
            [hive-knowledge.kanban.history :as history]
            [hive-knowledge.kanban.lifecycle]
            [hive-knowledge.kanban.milestone :as milestone]
            [hive-knowledge.kanban.schemas :as ks]
            [malli.core :as m]
            [malli.instrument :as mi]))

;; =============================================================================
;; Pure facets (schema-synthesized)
;; =============================================================================

(def ^:private Word [:enum "alpha" "beta" "kanban" "the" "fix" "src/a/b.clj" "#tag" ":kw" ""])

(hst/deftrifecta-from-schema extract-keywords-law
  hive-knowledge.kanban.context-for-task.scoring/extract-keywords
  {:in        [:cat [:maybe Word] [:maybe Word]]
   :out       ks/Keywords
   :rel       (fn [_ {:keys [keywords]}]
                (and (= keywords (distinct keywords))
                     (every? #(>= (count %) 3) keywords)
                     (not-any? scoring/stop-words keywords)))
   :num-tests 100})

(hst/deftrifecta-from-schema keyword-overlap-score-law
  hive-knowledge.kanban.context-for-task.scoring/keyword-overlap-score
  {:in        [:cat [:vector [:enum "alpha" "beta" "gamma"]] [:maybe [:enum "" "alpha" "alpha beta" "delta"]]]
   :out       [:double {:min 0.0 :max 1.0}]
   :rel       (fn [[kws text] out]
                (if (or (empty? kws) (str/blank? text))
                  (= 0.0 out)
                  (<= 0.0 out 1.0)))
   :num-tests 100})

(def ^:private TagsIn [:vector [:enum "epic" "milestone" "kanban" "todo"]])

(hst/deftrifecta-from-schema resolve-task-kind-law
  hive-knowledge.kanban.domain/resolve-task-kind
  {:in        TagsIn
   :out       domain/TaskKindMalli
   :rel       (fn [tags out]
                (= (:adt/variant out)
                   (cond (some #{"epic"} tags)      :task/epic
                         (some #{"milestone"} tags) :task/milestone
                         :else                      :task/regular)))
   :num-tests 100})

(hst/deftrifecta-from-schema has-milestone-tag-law
  hive-knowledge.kanban.milestone/has-milestone-tag?
  {:in        [:map [:tags TagsIn]]
   :out       :boolean
   :rel       (fn [entry out] (= out (boolean (some #{"milestone"} (:tags entry)))))
   :num-tests 100})

(def ^:private EntryIn
  [:map
   [:content [:map [:title {:optional true} :string]
              [:description {:optional true} :string]]]
   [:tags [:vector [:enum "kanban" "scope:project:p1" "todo"]]]])

(defn- project-entry [entry] (fetch/entry->pipeline-input entry "t-1"))

(hst/deftrifecta-from-schema entry->pipeline-input-law
  hive-knowledge.kanban.kanban-contracts-test/project-entry
  {:in        EntryIn
   :out       ks/PipelineInput
   :rel       (fn [entry out]
                (and (= "t-1" (:id out))
                     (= (or (get-in entry [:content :title]) "") (:title out))
                     (= (or (get-in entry [:content :description]) "") (:description out))
                     (= (when (some #{"scope:project:p1"} (:tags entry)) "scope:project:p1")
                        (:scope out))))
   :num-tests 100})

(def ^:private ResultIn
  [:or [:map [:ok [:map [:task :string] [:context {:optional true} :string]]]]
   [:map [:error [:enum :kanban/task-not-found :ctx/empty-input]] [:task-id :string]]])

(hst/deftrifecta-from-schema unwrap-fetch-law
  hive-knowledge.kanban.fetch/unwrap-fetch
  {:in        ResultIn
   :out       [:or [:map [:error :any] [:error-data :any]] [:map [:task :any]]]
   :rel       (fn [res out]
                (if (r/ok? res)
                  (= (get-in res [:ok :task]) (:task out))
                  (and (= (:error res) (:error out))
                       (= (dissoc res :error) (:error-data out)))))
   :num-tests 100})

(hst/deftrifecta-from-schema unwrap-one-law
  hive-knowledge.kanban.context-for-task.use-cases.gather/unwrap-one
  {:in        [:or [:map [:ok [:map [:summary :string] [:token-estimate :int]]]]
               [:map [:error [:enum :ctx/timeout :ctx/no-deps]]]]
   :out       ks/LegacyContext
   :rel       (fn [res out]
                (if (r/ok? res)
                  (= (get-in res [:ok :summary]) (:summary out))
                  (and (= "" (:summary out))
                       (= (:error res) (get-in out [:stats :error])))))
   :num-tests 100})

(hst/deftrifecta-from-schema make-memory-hit-law
  hive-knowledge.kanban.context-for-task.types/make-memory-hit
  {:in        [:map [:id :string] [:preview {:optional true} :string]
               [:score {:optional true} :double]]
   :out       [:map [:ok :any]]
   :rel       (fn [in out]
                (let [hit (:ok out)]
                  (and (= (:id in) (:id hit))
                       (= (or (:preview in) "") (:preview hit))
                       (= (or (:score in) 0.0) (:score hit))
                       (= 1.0 (:distance hit)))))
   :num-tests 100})

;; =============================================================================
;; Effectful surface — under malli instrumentation, stubbed ports
;; =============================================================================

(def ^:private kanban-nses
  '[hive-knowledge.kanban.domain hive-knowledge.kanban.epic
    hive-knowledge.kanban.milestone hive-knowledge.kanban.depth
    hive-knowledge.kanban.history hive-knowledge.kanban.enrichment
    hive-knowledge.kanban.fetch hive-knowledge.kanban.lifecycle
    hive-knowledge.kanban.context-for-task
    hive-knowledge.kanban.context-for-task.types
    hive-knowledge.kanban.context-for-task.scoring
    hive-knowledge.kanban.context-for-task.adapters
    hive-knowledge.kanban.context-for-task.events.pipeline
    hive-knowledge.kanban.context-for-task.use-cases.gather])

(defmacro ^:private instrumented
  "Run body with every kanban contract instrumented; collect violations."
  [& body]
  `(let [viol# (atom [])
         data# (select-keys (m/function-schemas) kanban-nses)]
     (mi/instrument! {:data data# :report (fn [t# d#] (swap! viol# conj [t# (:fn-name d#)]))})
     (try ~@body
          @viol#
          (finally (mi/unstrument! {:data data#})))))

(defn- stub-ports [entry]
  {:memory-search (reify p/MemorySearch
                    (search [_ _ _] [{:id "m1" :type :decision :preview "alpha beta" :tags ["x"]}]))
   :enrichment    (reify p/EnrichmentService (enrich [_ _ _ _] nil))
   :context-store (reify p/ContextStore (put-batch! [_ b] (zipmap (keys b) (repeat "ctx-1"))))
   :kg-gather     (reify p/KgGather (gather [_ _ _] {:nodes #{"m1"} :edges []}))
   :kg-facade     (reify p/KgFacade (get-entry [_ _] entry))})

(deftest kanban-contracts-hold-on-the-real-paths
  (let [entry {:content {:title "alpha task" :description "beta src/a/b.clj"}
               :tags ["kanban" "scope:project:p1"]}
        ports (stub-ports entry)
        viol  (instrumented
               (testing "context-for-task pipeline"
                 (is (r/ok? (pipeline/run ports {:id "t-1" :title "alpha" :description "beta"})))
                 (is (r/ok? (gather/gather-one ports {:id "t-1" :title "alpha"})))
                 (is (r/ok? (gather/gather-one-direct ports {:id "t-1" :title "alpha"})))
                 (is (r/err? (gather/gather-one ports nil)))
                 (is (r/err? (gather/gather-batch ports {:tasks []})))
                 (is (= 2 (get-in (gather/gather-batch ports {:tasks [{:id "a" :title "alpha"}
                                                                      {:id "b" :title "beta"}]})
                                  [:ok :stats :ok-count])))
                 (is (map? (gather/unwrap-batch (gather/gather-batch ports {:tasks [{:id "a" :title "x"}]}))))
                 (is (thrown? clojure.lang.ExceptionInfo (pipeline/pipeline [:no-such-step]))))
               (testing "fetch"
                 (is (r/ok? (fetch/fetch-with-context "t-1" ports)))
                 (is (= :ctx/empty-input (:error (fetch/fetch-with-context nil ports))))
                 (is (= :kanban/task-not-found
                        (:error (fetch/fetch-with-context "t-1" (stub-ports nil)))))
                 (is (= 1 (get-in (fetch/fetch-batch-with-context ["t-1"] ports)
                                  [:ok :stats :ok-count]))))
               (testing "types"
                 (is (r/err? (t/make-task {:id 1})))
                 (is (= :ctx/timeout (:error (t/err-timeout {:step :x}))))
                 (is (= :ctx/kg-failed (:error (t/context-error :ctx/kg-failed)))))
               (testing "adapters build a full port bundle"
                 (is (m/validate ks/FullPorts (adapters/default-ports)))
                 (is (m/validate ks/FullPorts (adapters/default-ports {:max-memory-results 3}))))
               (testing "late-bound surface degrades when the host is absent"
                 (with-redefs [requiring-resolve (fn [_] nil)]
                   (is (not (epic/epic-task? "t")) "no host: nil, never true")
                   (is (empty? (epic/find-child-task-ids "t")))
                   (is (= :no-children (:status (milestone/milestone-progress "m"))))
                   (is (= 0 (:excluded-count (milestone/milestone-boundary-filter [{:id "a"}]))))
                   (is (nil? (milestone/check-milestone-completion! "t")))
                   (is (= "." (get-in (first (depth/enrich-task-list-with-depth [{:id "a"}])) [:depth :indicator])))
                   (is (= 0 (:edge-count (depth/calculate-task-depth "t"))))
                   (is (= {:task-id "t" :entry nil :kg-edges {:outgoing [] :incoming []}}
                          (enrichment/capture-pre-done! "t")))
                   (is (nil? (enrichment/enrich-on-move! "t" "todo" "p")))
                   (is (domain/cascade-outcome? (epic/cascade-to-doing! "e" "/tmp" identity)))))
               (testing "facade"
                 (with-redefs [adapters/default-ports (constantly ports)]
                   (is (string? (:summary (cft/context-for-task {:task-id "t" :task-title "alpha"}))))
                   (is (r/ok? (cft/context-for-task! {:task-id "t" :task-title "alpha"})))
                   (is (contains? (cft/batch-context-for-tasks {:tasks [{:id "a" :title "alpha"}]}) "a"))
                   (is (nil? (cft/batch-context-for-tasks {:tasks []})))
                   (is (r/ok? (cft/batch-context-for-tasks! {:tasks [{:id "a" :title "x"}]}))))))]
    (is (empty? viol) (str "contract violations: " (pr-str viol)))))

;; =============================================================================
;; Contract coverage gate
;; =============================================================================

(cov/deftest-contract-coverage kanban-port-is-contracted
  {:paths  ["src/hive_knowledge/kanban"]
   :exempt {}})
