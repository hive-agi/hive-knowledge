;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.memory.smart-search-step-test
  "The step on the :memory/search chain: the switch, the time limit, and what
   the answer says about the enrichment. The enrichment itself is a fake
   handed to the step."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-knowledge.memory.config :as memcfg]
            [hive-knowledge.memory.kgmem :as kgmem]
            [hive-knowledge.memory.smart-search :as ss]))

(def ^:private store-rows
  (mapv (fn [i] {:id (str "e" i) :type "note" :tags [] :distance (* 0.01 i)
                 :title (str "The author of book " i " is writer " i)})
        (range 10)))

(defn- context
  ([] (context {}))
  ([extra]
   {:coeffects {:event [:memory/search {:query "author" :limit 10 :scope "all"}]}
    :effects   {:mcp-response
                {:type "text"
                 :text (json/write-str (merge {:results store-rows :count 10 :query "author"}
                                              extra))}}}))

(defn- answer [ctx]
  (json/read-str (get-in ctx [:effects :mcp-response :text]) :key-fn keyword))

(defn- run-step
  "CTX after both halves of the step, as the event router runs them."
  [ports ctx]
  (let [{:keys [before after]} (ss/step (merge {:enabled?   (constantly true)
                                                :enrich     (fn [{:keys [rows]}] (r/ok {:rows rows :late []}))
                                                :timeout-ms 2000}
                                               ports))]
    (after (before ctx))))

(deftest switched-off-the-answer-is-untouched
  (let [ctx (context)]
    (is (identical? (get-in ctx [:effects :mcp-response])
                    (get-in (run-step {:enabled? (constantly false)
                                       :enrich   (fn [_] (throw (ex-info "must not run" {})))}
                                      ctx)
                            [:effects :mcp-response])))))

(deftest the-switch-is-off-unless-the-operator-sets-it
  (let [resolved (fn [overrides env]
                   (memcfg/smart-search-enabled? {:overrides-fn (constantly overrides)
                                                  :env-fn       env}))]
    (is (false? (resolved {} (constantly nil))))
    (is (true? (resolved {} {"HIVE_SMART_SEARCH" "true"})))
    (is (true? (resolved {:smart-search-enabled? true} (constantly nil))))
    (is (false? (resolved {:smart-search-enabled? false} {"HIVE_SMART_SEARCH" "true"}))
        "the config file wins over the environment")
    (is (false? (resolved {:smart-search-enabled? "maybe"} (constantly nil)))
        "a value that cannot be read is off")))

(deftest an-enriched-answer-says-so
  (let [out (answer (run-step {} (context)))]
    (is (true? (:enriched? out)))
    (is (= {:status "enriched"} (:enrichment out)))
    (is (= (mapv :id store-rows) (mapv :id (:results out))))))

(deftest a-step-over-its-limit-says-so
  (let [never (promise)
        out   (answer (run-step {:enrich (fn [_] @never) :timeout-ms 30} (context)))]
    (is (false? (:enriched? out)))
    (is (= "timeout" (get-in out [:enrichment :status])))
    (is (re-find #"30 ms" (get-in out [:enrichment :reason])))
    (is (= (mapv :id store-rows) (mapv :id (:results out)))
        "the store's answer is still there, in its order")))

(deftest a-failed-step-says-so
  (doseq [enrich [(fn [_] (r/err :smart-search/failed {:message "graph down"}))
                  (fn [_] (throw (ex-info "graph down" {})))]]
    (let [out (answer (run-step {:enrich enrich} (context)))]
      (is (false? (:enriched? out)))
      (is (= "failed" (get-in out [:enrichment :status])))
      (is (re-find #"graph down" (get-in out [:enrichment :reason]))))))

(deftest a-part-that-came-late-is-named
  (let [out (answer (run-step {:enrich (fn [{:keys [rows]}] (r/ok {:rows rows :late ["tag search"]}))}
                              (context)))]
    (is (true? (:enriched? out)))
    (is (= "partial" (get-in out [:enrichment :status])))
    (is (re-find #"tag search" (get-in out [:enrichment :reason])))))

(deftest an-answer-that-is-not-a-search-answer-passes
  (doseq [response [nil {:isError true :text "{}"} {:text "not json"} {:text "[1]"}]]
    (is (= response (get-in (run-step {} (assoc-in (context) [:effects :mcp-response] response))
                            [:effects :mcp-response])))))

;; ---------------------------------------------------------------------------
;; The real enrichment, over an in-memory graph
;; ---------------------------------------------------------------------------

(def ^:private graph
  (kgmem/->in-mem {:edges [{:from "e3" :to "e2" :relation :supersedes}]}))

(def ^:private no-additions
  {:tag-hits (constantly {}) :linked (constantly #{})})

(defn- enriched-ids [ctx]
  (let [enrich #(binding [kgmem/*kgmem* graph] (ss/enrich no-additions %))]
    (mapv :id (:results (answer (run-step {:enrich enrich} ctx))))))

(deftest ten-results-keep-the-store-order
  (is (= ["e0" "e1" "e3" "e4" "e5" "e6" "e7" "e8" "e9"] (enriched-ids (context)))
      "the replaced entry is gone, every other row keeps its place"))

(deftest a-lookup-that-fails-is-named
  (let [boom   (fn [& _] (throw (ex-info "store down" {})))
        status (fn [lookups]
                 (:enrichment (answer (run-step {:enrich #(binding [kgmem/*kgmem* graph]
                                                            (ss/enrich lookups %))}
                                                (context)))))]
    (doseq [[lookups source] [[(assoc no-additions :tag-hits boom) #"tag search"]
                              [(assoc no-additions :linked boom) #"graph links"]]]
      (let [{:keys [status reason]} (status lookups)]
        (is (= "partial" status))
        (is (re-find source reason))))
    (is (= {:status "enriched"} (status no-additions)))))

(deftest lookups-that-never-answer-leave-time-for-the-rest
  (let [never (fn [& _] @(promise))
        run   (fn [lookups]
                (answer (run-step {:timeout-ms 4000
                                   :enrich     #(binding [kgmem/*kgmem* graph] (ss/enrich lookups %))}
                                  (context))))]
    (testing "a late tag search"
      (let [out (run (assoc no-additions :tag-hits never))]
        (is (= "partial" (get-in out [:enrichment :status])))
        (is (re-find #"tag search" (get-in out [:enrichment :reason])))
        (is (not-any? #{"e2"} (map :id (:results out))) "supersession was still applied")))
    (testing "both graph passes late, one after the other"
      (let [out (run {:tag-hits (constantly {"t" #{"author"}}) :linked never})]
        (is (= "partial" (get-in out [:enrichment :status])))
        (is (re-find #"results.*tag hits" (get-in out [:enrichment :reason])))))))

(deftest the-live-lookups-do-not-hide-a-failure
  (let [boom (fn [& _] (throw (ex-info "store down" {})))]
    (is (thrown? clojure.lang.ExceptionInfo
                 (@#'ss/query-entries-by-tags ["a" "b"] nil boom)))
    (is (thrown? clojure.lang.ExceptionInfo (@#'ss/expand-via-kg ["e1"] boom)))
    (is (= {"x" #{"a" "b"}} (@#'ss/query-entries-by-tags ["a" "b"] nil (constantly ["x"]))))
    (is (= #{"n"} (@#'ss/expand-via-kg ["e1"] (constantly ["n" "e1"]))))))

(deftest rows-the-search-handler-already-checked-are-not-checked-again
  (testing "the handler's rule knows more: a newer entry that expired hides nothing"
    (is (= (mapv :id store-rows)
           (enriched-ids (context {:superseded {:status "filtered" :left-out 0}})))))
  (testing "a check that did not happen is made here"
    (is (not (some #{"e2"} (enriched-ids (context {:superseded {:status "unavailable"}})))))))
