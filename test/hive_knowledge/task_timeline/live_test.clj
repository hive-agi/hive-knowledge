;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.task-timeline.live-test
  "The live ports, driven entirely through the injectable readers: no host, no
   board, no store. Covers what the pure core cannot — absent services, unknown
   ids, an archive-only history and the read bounds a scope query forwards."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.task-timeline.live :as live]
            [hive-knowledge.task-timeline.ports :as ports]
            [hive-knowledge.task-timeline.schema :as s]
            [malli.core :as m])
  (:import [java.time Instant]
           [java.util Date]))

(defn- ms [iso] (.toEpochMilli (Instant/parse iso)))

(def ^:private board
  [{:id "t-live" :title "Live" :project "hive" :status "done"
    :created "2026-07-01T10:00:00Z" :started "2026-07-02T10:00:00Z"}
   {:id "t-todo" :title "Todo" :project "hive" :status "todo"
    :created "2026-08-01T10:00:00Z"}
   {:id "t-elsewhere" :title "Elsewhere" :project "till" :status "todo"
    :created "2026-08-02T10:00:00Z"}])

(def ^:private mutation-rows
  {"t-live" [{:mem-mutation/entry-id "t-live" :mem-mutation/op :kanban-done
              :mem-mutation/timestamp (Date. (long (ms "2026-07-05T12:00:00Z")))
              :mem-mutation/data (pr-str {:old-status "doing" :new-status "done"})}
             {:mem-mutation/entry-id "t-live" :mem-mutation/op :log-access
              :mem-mutation/timestamp (Date. (long (ms "2026-07-06T12:00:00Z")))}]})

(def ^:private archive-rows
  [{:done-task/id "t-archived" :done-task/title "Archived only" :done-task/scope "hive"
    :done-task/completed-at (Date. (long (ms "2026-06-02T00:00:00Z")))
    :done-task/archived-at (Date. (long (ms "2026-06-02T00:00:00Z")))}
   {:done-task/id "t-live" :done-task/title "Live" :done-task/scope "hive"
    :done-task/completed-at (Date. (long (ms "2026-07-05T12:00:09Z")))
    :done-task/archived-at (Date. (long (ms "2026-07-05T12:00:09Z")))}])

(def ^:private read-log (atom []))

(defn- sources
  "Sources over the fixtures, with only the named seams present."
  [& [{:keys [kanban mutations archive] :or {kanban true mutations true archive true}}]]
  (reset! read-log [])
  (live/sources
   (cond-> {}
     kanban    (assoc :kanban-read (fn [id] (first (filter #(= id (:id %)) board)))
                      :kanban-list (fn [q] (if-let [p (:project-id q)]
                                             (filter #(= p (:project %)) board)
                                             board)))
     mutations (assoc :mutations (fn [id] (swap! read-log conj [:mut id]) (mutation-rows id)))
     archive   (assoc :archive (fn [] (swap! read-log conj [:archive]) archive-rows)))))

;; =============================================================================
;; Source shape
;; =============================================================================

(deftest every-source-may-be-absent
  (is (ports/sources? (sources)))
  (is (ports/sources? (sources {:kanban false :mutations false :archive false})))
  (is (= {} (sources {:kanban false :mutations false :archive false})))
  (is (ports/sources? (sources {:mutations false})))
  (is (not (contains? (sources {:mutations false}) :mutations))))

(deftest ports-normalize-and-bound-their-rows
  (testing "a provider Task is normalized; an unknown status is dropped"
    (is (= [{:id "t-live" :title "Live" :scope "hive" :status :done
             :created "2026-07-01T10:00:00Z" :started "2026-07-02T10:00:00Z"}]
           (ports/entries-by-id (:kanban (sources)) ["t-live" "nope"]))))
  (testing "an id-less row is not an entry"
    (is (= [] (ports/entries-by-id (:kanban (sources {:kanban false})) [])))
    (is (= [] (ports/entries-in-scope (live/kanban-entries (constantly nil) (constantly [{:title "no id"}]))
                                      {:scope "hive"}))))
  (testing "an unusable mutation op and an unusable stamp drop the row"
    (is (= [:kanban-done :log-access]
           (mapv :op (ports/mutations-for (:mutations (sources)) ["t-live"]))))
    (is (= 2 (count (ports/mutations-for (:mutations (sources)) ["t-live"]))))))

(deftest archive-id-set-is-cut-client-side
  (is (= ["t-live"] (mapv :task-id (ports/archived-for (:archive (sources)) ["t-live" "nope"]))))
  (is (= [] (ports/archived-for (:archive (sources)) ["nope"]))))

;; =============================================================================
;; timeline
;; =============================================================================

(deftest one-task-timeline-over-every-source
  (let [result (live/timeline {:task_id "t-live" :sources (sources)})]
    (is (m/validate s/Timeline result))
    (is (= [:created :started :done :archived :log-access] (mapv :kind (:events result))))
    (is (= (- (ms "2026-07-05T12:00:00Z") (ms "2026-07-01T10:00:00Z"))
           (get-in result [:derived :lead-time-ms])))))

(deftest an-archive-only-history-still-answers
  (let [result (live/timeline {:task_id "t-archived"
                              :sources (sources {:kanban false :mutations false})})]
    (is (= "t-archived" (get-in result [:task :id])))
    (is (= [:done :archived] (mapv :kind (:events result))))
    (is (= :done (get-in result [:task :status])))))

(deftest missing-services-degrade-rather-than-fail
  (testing "no mutation trail"
    (let [result (live/timeline {:task_id "t-live" :sources (sources {:mutations false})})]
      (is (= [:created :started :done :archived] (mapv :kind (:events result)))
          "the archive's done and the board's stamps still land")))
  (testing "no archive"
    (is (= [:created :started :done :log-access]
           (mapv :kind (:events (live/timeline {:task_id "t-live" :sources (sources {:archive false})}))))))
  (testing "board only"
    (is (= [:created :started]
           (mapv :kind (:events (live/timeline {:task_id "t-live"
                                                :sources (sources {:mutations false :archive false})}))))))
  (testing "no source at all"
    (is (= :tl/not-found (:error (live/timeline {:task_id "t-live"
                                                 :sources (sources {:kanban false :mutations false :archive false})}))))))

(deftest unknown-and-missing-ids
  (is (= :tl/not-found (:error (live/timeline {:task_id "nope" :sources (sources)}))))
  (is (= :tl/missing-task-id (:error (live/timeline {:sources (sources)}))))
  (is (= :tl/missing-task-id (:error (live/timeline {:task_id "  " :sources (sources)}))))
  (is (= "t-live" (get-in (live/timeline {:task-id "t-live" :sources (sources)}) [:task :id]))
      "the snake/kebab spellings both work"))

(deftest the-dedupe-window-is-forwarded
  (testing "the mutation-log done and the archive done are 9s apart"
    (is (= 5 (count (:events (live/timeline {:task_id "t-live" :sources (sources)}))))
        "the default window collapses them")
    (is (= 6 (count (:events (live/timeline {:task_id "t-live"
                                             :sources (sources)
                                             :dedupe-window-ms 0}))))
        "window 0 keeps both")))

;; =============================================================================
;; evolution
;; =============================================================================

(deftest scope-evolution-over-a-window
  (let [result (live/evolution {:project_id "hive" :from "2026-06" :to "2026-08" :sources (sources)})]
    (is (m/validate s/Evolution result))
    (is (= 2 (:tasks result)))
    (is (= {:created 2 :started 1 :done 1} (:totals result)))))

(deftest evolution-forwards-a-bounded-scope-query
  (live/evolution {:project_id "hive" :from "2026-07" :to "2026-07" :sources (sources)})
  (testing "the board read is bounded and scoped per project"
    (is (every? #(= :mut (first %)) (filter #(= 2 (count %)) @read-log))))
  (testing "the aggregate refilters whatever the port returned"
    (is (= 1 (:tasks (live/evolution {:project_id "till" :from "2026-08" :to "2026-08"
                                      :sources (sources)}))))))

(deftest a-scope-set-is-accepted
  (is (= 3 (:tasks (live/evolution {:project_id #{"hive" "till"} :from "2026-06" :to "2026-08"
                                    :sources (sources)})))))

(deftest bad-evolution-input
  (is (= :tl/missing-scope (:error (live/evolution {:from "2026-01" :to "2026-02" :sources (sources)}))))
  (is (= :tl/missing-scope (:error (live/evolution {:project_id #{} :from "2026-01" :to "2026-02"
                                                   :sources (sources)}))))
  (is (= :tl/bad-window (:error (live/evolution {:project_id "hive" :sources (sources)}))))
  (is (= :tl/bad-window (:error (live/evolution {:project_id "hive" :from "2026-13" :to "2026-02"
                                                 :sources (sources)})))))

(deftest empty-scope-and-empty-window
  (is (= {:tasks 0 :months []}
         (select-keys (live/evolution {:project_id "hive" :from "2026-08" :to "2026-06"
                                       :sources (sources)})
                      [:tasks :months]))))

;; =============================================================================
;; windows
;; =============================================================================

(deftest window-parsing
  (let [now (ms "2026-11-14T12:00:00Z")]
    (is (= ["2026-05" "2026-11"] (live/window->months "6m" "UTC" now)))
    (is (= ["2026-10" "2026-11"] (live/window->months " 1M " "UTC" now)))
    (is (= ["2025-11" "2026-11"] (live/window->months "1y" "UTC" now)))
    (is (= ["2026-11" "2026-11"] (live/window->months "1d" "UTC" now)))
    (is (nil? (live/window->months "0m" "UTC" now)))
    (is (nil? (live/window->months "6" "UTC" now)))
    (is (nil? (live/window->months "m" "UTC" now)))
    (is (nil? (live/window->months nil "UTC" now)))))
