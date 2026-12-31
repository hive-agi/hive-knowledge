(ns hive-knowledge.graph-algos.synth.scheduler-test
  "The scheduler over its `m/=>` contracts, with stub ISynthLoop records.
   start! is never called: it would fire real periodic dispatch."
  (:require [clojure.test :refer [deftest is]]
            [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.synth.scheduler :as sched]
            [hive-dsl.result :as r]
            [hive-test.golden :refer [deftest-golden]]))

(defrecord StubLoop [loop-name sleep-ms]
  p/ISynthLoop
  (-loop-name [_] loop-name)
  (-run [_ _ _]
    (when (pos? sleep-ms) (Thread/sleep (long sleep-ms)))
    (r/ok {:loop loop-name})))

(defn- scenario []
  (let [s (sched/make-scheduler)]
    (p/-schedule s (->StubLoop :kcore 0) "cron")
    {:unmeasured (:error (p/-schedule s (->StubLoop :gaps 0) "cron"))
     :trigger    (p/-trigger s :kcore {})
     :unknown    (:error (p/-trigger s :nope {}))
     :status     (-> (sched/status-all s) :kcore
                     (select-keys [:period-ms :budget-ms :suspended? :cron]))
     :resume     (sched/resume! s :kcore)
     :resume-bad (:error (sched/resume! s :nope))
     :stop-idle  (sched/stop! s)}))

(deftest-golden scheduler-golden
  "test/golden/graph_algos/synth/scheduler.edn"
  (scenario))

(deftest over-budget-run-suspends-its-loop
  (let [s (sched/make-scheduler)]
    (p/-schedule s (->StubLoop :hits 0) "cron")
    ;; tighten this registry's budget so a 200 ms run exceeds it
    (swap! (:registry s) assoc-in [:hits :budget-ms] 20)
    (swap! (:registry s) assoc-in [:hits :loop] (->StubLoop :hits 200))
    (is (= :loop/over-budget (:error (p/-trigger s :hits {}))))
    (is (true? (get-in (sched/status-all s) [:hits :suspended?])))
    (is (= :loop/suspended (:error (p/-trigger s :hits {}))))
    (sched/resume! s :hits)
    (is (false? (get-in (sched/status-all s) [:hits :suspended?])))))
