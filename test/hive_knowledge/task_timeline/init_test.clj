;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.task-timeline.init-test
  "The two extension keys are registered and forward into the live facade.
   Registration is driven through `resolve-all-extensions`'s public twin,
   `init!`, against the host registry; the forwarding is driven through the
   resolved vars with injected sources, so no board or host store is needed."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.init :as init]
            [hive-knowledge.task-timeline.live :as live]
            [hive-knowledge.task-timeline.schema :as s]
            [malli.core :as m]))

(deftest both-timeline-keys-are-in-the-manifest
  (let [keys (init/registered-keys)]
    (is (contains? keys :tl/timeline))
    (is (contains? keys :tl/evolution)))
  (testing "and nothing else claims the :tl/ prefix"
    (is (= #{:tl/timeline :tl/evolution}
           (into #{} (filter #(= "tl" (namespace (if (keyword? %) % (keyword (name %)))))) (init/registered-keys))))))

(deftest the-manifest-resolves-to-the-live-fns
  (let [{:keys [extensions]} (#'init/resolve-all-extensions)]
    (is (= #'live/timeline (get extensions :tl/timeline)))
    (is (= #'live/evolution (get extensions :tl/evolution)))))

(deftest the-registered-fns-forward-and-stay-contracted
  (let [entry {:id "t1" :title "T" :project "hive" :status "done"
               :created "2026-07-01T10:00:00Z"}
        srcs  (live/sources {:kanban-read (fn [_] entry)
                             :kanban-list (fn [_] [entry])})
        result (live/timeline {:task_id "t1" :sources srcs})]
    (is (m/validate s/Timeline result))
    (is (= [:created] (mapv :kind (:events result))))
    (testing "an unused archive row never fails the read"
      (is (= :tl/not-found (:error (live/timeline {:task_id "nope" :sources srcs}))))))
  (testing "evolution answers a dense empty histogram for a scope with no tasks"
    (let [result (live/evolution {:project_id "empty" :from "2026-07" :to "2026-08"
                                  :sources (live/sources {})})]
      (is (= {:tasks 0} (select-keys result [:tasks])))
      (is (= 2 (count (:months result)))))))

;; keep the Date import honest for readers of this ns
(def ^:private _unused java.util.Date)
