;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.memory.event-step-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-knowledge.agent.memory-interceptors :as mi]
            [hive-knowledge.memory.config :as memcfg]
            [hive-knowledge.memory.event-step :as event-step]
            [hive-knowledge.memory.smart-search :as ss]
            [hive.events :as ev]
            [taoensso.timbre :as log]))

(use-fixtures :each
  (fn [f]
    (let [before (ev/registry-snapshot)]
      (ev/restore-registry! {})
      (try (f) (finally (ev/restore-registry! before))))))

(defn- logged
  "What F logs at warn or above, as one string."
  [f]
  (let [lines (atom [])]
    (log/with-merged-config
      {:min-level :warn
       :appenders {:println {:enabled? false}
                   :probe   {:enabled? true
                             :fn (fn [{:keys [msg_]}] (swap! lines conj (force msg_)))}}}
      (f))
    (str/join "\n" @lines)))

(deftest a-step-on-a-missing-event-is-a-warning-that-names-it
  (let [status (atom nil)
        text   (logged #(reset! status (event-step/append! ::no-such-event {:id ::step})))]
    (is (= :missing @status))
    (is (str/includes? text (str ::no-such-event)))
    (is (str/includes? text (str ::step)))
    (is (not (str/includes? text "already")))))

(deftest a-step-is-appended-once
  (ev/reg-event-fx ::event (fn [_ _] {}))
  (is (= :appended (event-step/append! ::event {:id ::step})))
  (is (= "" (logged #(is (= :present (event-step/append! ::event {:id ::step}))))))
  (is (= [::step] (mapv :id (ev/get-interceptors ::event)))))

(deftest the-switch-is-read-for-every-event
  (let [on?  (atom false)
        step (event-step/switched #(deref on?) {:id     ::step
                                                :before #(assoc % :before-ran true)
                                                :after  #(assoc % :after-ran true)})
        run  #((:after step) ((:before step) {}))]
    (is (= {} (select-keys (run) [:before-ran :after-ran])))
    (reset! on? true)
    (is (= {:before-ran true :after-ran true} (select-keys (run) [:before-ran :after-ran])))
    (testing "a switch turned off between the halves does not split the step"
      (let [ctx ((:before step) {})]
        (reset! on? false)
        (is (:after-ran ((:after step) ctx)))))))

(deftest every-memory-step-is-off-by-default
  (let [defaults {:overrides-fn (constantly {}) :env-fn (constantly nil)}]
    (is (false? (memcfg/smart-search-enabled? defaults)))
    (is (false? (memcfg/carto-filter-enabled? defaults)))
    (is (false? (memcfg/access-tracking-enabled? defaults))))
  (is (true? (memcfg/carto-filter-enabled? {:overrides-fn (constantly {:carto-filter-enabled? true})
                                            :env-fn       (constantly nil)})))
  (is (true? (memcfg/access-tracking-enabled? {:overrides-fn (constantly {})
                                               :env-fn {"HIVE_MEMORY_ACCESS_TRACKING" "true"}}))))

(deftest registered-and-switched-off-the-steps-change-nothing
  (let [seen     (atom nil)
        response {:type "text" :text "{\"results\":[{\"id\":\"s\",\"type\":\"snippet\"}],\"query\":\"q\"}"}]
    (doseq [event [:memory/query :memory/search :memory/get]]
      (ev/reg-event-fx event (fn [_ [_ params]] (reset! seen params) {:mcp-response response})))
    (mi/register-interceptors! {:carto-filter? (constantly false) :tracking? (constantly false)})
    (is (true? (ss/register! (constantly false))))
    (is (every? true? (vals (mi/interceptors-applied?))))
    (let [ctx (ev/dispatch-sync [:memory/search {:query "q" :limit 3}])]
      (is (= {:query "q" :limit 3} @seen) "the handler gets the caller's own params")
      (is (identical? response (get-in ctx [:effects :mcp-response]))))))
