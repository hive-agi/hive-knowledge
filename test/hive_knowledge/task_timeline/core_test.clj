;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.task-timeline.core-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.task-timeline.core :as tl]
            [hive-knowledge.task-timeline.evolution :as evolution]
            [hive-knowledge.task-timeline.fold :as fold]
            [hive-knowledge.task-timeline.ports :as ports]
            [hive-knowledge.task-timeline.schema :as s]
            [hive-knowledge.task-timeline.time :as t]
            [hive-schemas.test :as hst]
            [malli.core :as m])
  (:import [java.time Instant]
           [java.util Date]))

;; =============================================================================
;; Stubs
;; =============================================================================

(defrecord StubKanban [entries]
  ports/IKanbanEntries
  (entries-by-id [_ ids] (filter (comp (set ids) :id) entries))
  (entries-in-scope [_ {:keys [scope]}]
    (filter #(if (set? scope) (scope (:scope %)) (= scope (:scope %))) entries)))

(defrecord StubMutations [rows]
  ports/IMutationLog
  (mutations-for [_ ids] (filter (comp (set ids) :task-id) rows)))

(defrecord StubArchive [rows]
  ports/IDoneArchive
  (archived-for [_ ids] (filter (comp (set ids) :task-id) rows)))

(defrecord RecordingMutations [inner calls]
  ports/IMutationLog
  (mutations-for [_ ids] (swap! calls conj (vec ids)) (ports/mutations-for inner ids)))

(defn- ms [iso] (.toEpochMilli (Instant/parse iso)))

(def ^:private entries
  [{:id "t-full" :title "Full" :scope "hive" :status :done
    :created "2026-07-01T10:00:00-0300" :started "2026-07-02T10:00:00-0300"}
   {:id "t-old" :title "Pre-July" :scope "hive" :status :done
    :created "2026-04-10T09:00:00-0300"}
   {:id "t-reopened" :title "Reopened" :scope "hive" :status :done
    :created "2026-08-01T00:00:00Z"}
   {:id "t-other" :title "Elsewhere" :scope "till" :status :todo
    :created "2026-08-05T00:00:00Z"}])

(def ^:private mutation-rows
  [{:task-id "t-full" :op :kanban-move :at (Date. (long (ms "2026-07-02T13:00:05Z")))
    :from :todo :to :inprogress}
   {:task-id "t-full" :op :kanban-done :at (ms "2026-07-05T12:00:00Z") :from :inprogress}
   {:task-id "t-full" :op :kanban-done :at (ms "2026-07-05T12:00:04Z") :from :inprogress}
   {:task-id "t-reopened" :op :kanban-done :at (ms "2026-08-02T00:00:00Z")}
   {:task-id "t-reopened" :op :kanban-move :at (ms "2026-08-03T00:00:00Z") :from :done :to :inprogress}
   {:task-id "t-reopened" :op :kanban-done :at (ms "2026-09-01T00:00:00Z")}])

(def ^:private archive-rows
  [{:task-id "t-full" :completed-at (ms "2026-07-05T12:00:09Z") :archived-at (ms "2026-07-05T12:00:09Z")}
   {:task-id "t-old" :title "Pre-July" :scope "hive"
    :completed-at (ms "2026-04-20T12:00:00Z") :archived-at (ms "2026-04-20T12:00:00Z")}
   {:task-id "t-orphan" :title "Archive only" :scope "hive"
    :completed-at (ms "2026-05-02T00:00:00Z") :archived-at (ms "2026-05-02T00:00:00Z")}])

(def ^:private sources
  {:kanban    (->StubKanban entries)
   :mutations (->StubMutations mutation-rows)
   :archive   (->StubArchive archive-rows)})

;; =============================================================================
;; Synthesized properties
;; =============================================================================

(defn- ordered? [events] (= events (fold/order events)))

(hst/deftrifecta-from-schema fold-yields-an-ordered-valid-timeline
  hive-knowledge.task-timeline.fold/fold-timeline
  {:in        s/TaskSources
   :out       [:maybe s/Timeline]
   :rel       (fn [in out]
                (if (nil? out)
                  (every? empty? [(:entry in) (:mutations in) (:archive in)])
                  (and (ordered? (:events out))
                       (every? #(= (get-in out [:task :id]) (:task-id %)) (:events out))
                       (= (:events out) (fold/dedupe-events (:events out))))))
   :mutation  false
   :num-tests 150})

(hst/deftrifecta-from-schema coercion-is-total
  hive-knowledge.task-timeline.time/->ms
  {:in        [:maybe s/TimeLike]
   :out       [:maybe s/Ms]
   :rel       (fn [in out] (if (m/validate s/Ms in) (= in out) true))
   :mutation  false
   :num-tests 200})

;; =============================================================================
;; Time
;; =============================================================================

(deftest every-source-spelling-of-a-time-coerces
  (let [want (ms "2026-09-19T16:42:11Z")]
    (doseq [spelling ["2026-09-19T13:42:11-0300"
                      "2026-09-19T13:42:11-03:00"
                      "2026-09-19T13:42:11.000-03:00[America/Fortaleza]"
                      "2026-09-19T16:42:11Z"
                      (Date. (long want))
                      (Instant/ofEpochMilli want)
                      want]]
      (is (= want (t/->ms spelling)) (str spelling))))
  (doseq [junk [nil "" "  " "yesterday" -1 :kw 1.5]]
    (is (nil? (t/->ms junk)) (pr-str junk))))

(deftest months
  (is (= ["2026-11" "2026-12" "2027-01"] (t/months-between "2026-11" "2027-01")))
  (is (= ["2026-04"] (t/months-between "2026-04" "2026-04")))
  (is (= [] (t/months-between "2026-05" "2026-04")))
  (testing "zone decides the bucket at a month edge"
    (let [edge (ms "2026-08-01T01:00:00Z")]
      (is (= "2026-08" (t/month-of edge)))
      (is (= "2026-07" (t/month-of edge "America/Fortaleza"))))))

;; =============================================================================
;; Fold
;; =============================================================================

(deftest three-sources-fold-into-one-deduped-ordered-timeline
  (let [{:keys [task events derived] :as timeline} (tl/timeline sources "t-full")]
    (is (m/validate s/Timeline timeline))
    (is (= {:id "t-full" :title "Full" :scope "hive" :status :done} task))
    (is (= [[:created :kanban] [:started :kanban] [:done :mutation-log] [:archived :archive]]
           (mapv (juxt :kind :source) events))
        "started x2, done x3 collapse; the earliest witness is kept")
    (is (= {:lead-time-ms  (- (ms "2026-07-05T12:00:00Z") (ms "2026-07-01T13:00:00Z"))
            :cycle-time-ms (- (ms "2026-07-05T12:00:00Z") (ms "2026-07-02T13:00:00Z"))
            :reopened?     false
            :touches       2}
           derived))))

(deftest a-task-with-no-transitions-still-has-a-timeline
  (let [{:keys [events derived]} (tl/timeline sources "t-old")]
    (is (= [:created :done :archived] (mapv :kind events)))
    (is (= [:kanban :archive :archive] (mapv :source events)))
    (is (pos? (:lead-time-ms derived)))
    (is (nil? (:cycle-time-ms derived)))))

(deftest reopening-is-derived-and-lead-time-runs-to-the-last-done
  (let [{:keys [events derived]} (tl/timeline sources "t-reopened")]
    (is (= [:created :done :started :done] (mapv :kind events)))
    (is (:reopened? derived))
    (is (= 3 (:touches derived)))
    (is (= (- (ms "2026-09-01T00:00:00Z") (ms "2026-08-01T00:00:00Z")) (:lead-time-ms derived)))
    (is (= (- (ms "2026-09-01T00:00:00Z") (ms "2026-08-03T00:00:00Z")) (:cycle-time-ms derived)))))

(deftest dedupe-is-bounded-by-the-window-and-by-adjacency
  (let [done (fn [at] {:task-id "x" :at at :kind :done :source :mutation-log})]
    (is (= 1 (count (fold/dedupe-events [(done 0) (done 1000) (done 2000)]))))
    (is (= 2 (count (fold/dedupe-events [(done 0) (done 1000)] 500))))
    (is (= 3 (count (fold/dedupe-events
                     [(done 0) {:task-id "x" :at 10 :kind :started :source :mutation-log} (done 20)]))))))

(deftest any-source-may-be-missing
  (testing "absent providers"
    (is (= [:created :started] (mapv :kind (:events (tl/timeline (select-keys sources [:kanban]) "t-full")))))
    (is (= [:started :done] (mapv :kind (:events (tl/timeline (select-keys sources [:mutations]) "t-full")))))
    (is (= {:id "t-orphan" :title "Archive only" :scope "hive" :status :done}
           (:task (tl/timeline (select-keys sources [:archive]) "t-orphan"))))
    (is (nil? (tl/timeline {} "t-full")))
    (is (nil? (tl/timeline {:kanban nil :mutations nil :archive nil} "t-full"))))
  (testing "unknown id"
    (is (nil? (tl/timeline sources "nope")))
    (is (= ["t-old"] (mapv (comp :id :task) (tl/timelines sources ["nope" "t-old" "t-old"])))))
  (testing "unusable times drop the event, not the task"
    (let [timeline (fold/fold-timeline {:entry {:id "t" :created "garbage" :started nil}})]
      (is (= [] (:events timeline)))
      (is (= {:lead-time-ms nil :cycle-time-ms nil :reopened? false :touches 0} (:derived timeline))))))

(deftest rows-of-another-task-never-leak-in
  (let [timeline (fold/fold-timeline
                  {:entry     {:id "a" :created 1000}
                   :mutations [{:task-id "b" :op :kanban-done :at 2000}]
                   :archive   {:task-id "a" :archived-at 3000}})]
    (is (= [:created :archived] (mapv :kind (:events timeline))))))

(deftest deletion-is-a-status
  (let [timeline (fold/fold-timeline
                  {:mutations [{:task-id "d" :op :kanban-move :at 1000 :from :todo :to :review}
                               {:task-id "d" :op :kanban-delete :at 2000 :from :review}]})]
    (is (= [:moved :deleted] (mapv :kind (:events timeline))))
    (is (= :deleted (get-in timeline [:task :status])))))

;; =============================================================================
;; Ports
;; =============================================================================

(deftest ports-are-read-once-per-call-in-batch
  (let [calls   (atom [])
        sources (assoc sources :mutations (->RecordingMutations (:mutations sources) calls))]
    (tl/timelines sources ["t-full" "t-old" "t-full"])
    (is (= [["t-full" "t-old"]] @calls))
    (reset! calls [])
    (tl/evolution sources {:scope "hive" :from "2026-04" :to "2026-09"})
    (is (= [["t-full" "t-old" "t-reopened"]] @calls))))

(deftest sources-is-a-checked-value
  (is (ports/sources? sources))
  (is (ports/sources? {}))
  (is (not (ports/sources? {:kanban (->StubArchive [])})))
  (is (not (ports/sources? {:kanbn (:kanban sources)}))))

;; =============================================================================
;; Evolution
;; =============================================================================

(deftest scope-evolution-over-a-month-window
  (let [result (tl/evolution sources {:scope "hive" :from "2026-04" :to "2026-09"})]
    (is (m/validate s/Evolution result))
    (is (= 3 (:tasks result)))
    (is (= [{:month "2026-04" :created 1 :started 0 :done 1}
            {:month "2026-05" :created 0 :started 0 :done 0}
            {:month "2026-06" :created 0 :started 0 :done 0}
            {:month "2026-07" :created 1 :started 1 :done 1}
            {:month "2026-08" :created 1 :started 1 :done 0}
            {:month "2026-09" :created 0 :started 0 :done 1}]
           (:months result))
        "a reopened task counts its LAST done")
    (is (= {:created 3 :started 2 :done 3} (:totals result)))))

(deftest the-window-and-the-scope-both-cut
  (is (= {:tasks 1 :totals {:created 0 :started 0 :done 1}}
         (select-keys (tl/evolution sources {:scope "hive" :from "2026-09" :to "2026-09"})
                      [:tasks :totals])))
  (is (= 1 (:tasks (tl/evolution sources {:scope "till" :from "2026-01" :to "2026-12"}))))
  (is (= 4 (:tasks (tl/evolution sources {:scope #{"hive" "till"} :from "2026-01" :to "2026-12"}))))
  (is (= {:tasks 0 :months []}
         (select-keys (tl/evolution sources {:scope "hive" :from "2026-09" :to "2026-04"})
                      [:tasks :months])))
  (is (= 0 (:tasks (tl/evolution {} {:scope "hive" :from "2026-04" :to "2026-09"})))))

(deftest aggregate-refilters-scope-whatever-the-port-returned
  (let [all (tl/timelines sources (map :id entries))]
    (is (= 1 (:tasks (evolution/aggregate all {:scope "till" :from "2026-01" :to "2026-12"}))))))
