;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.distill.live-test
  "The emergence listener seam and the live boundary's pure helpers.
   Listeners are passed as data to notify-synthetic-created!; the registered
   set is touched only through register/unregister and restored."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.distill.config :as config]
            [hive-knowledge.distill.ledger :as ledger]
            [hive-knowledge.distill.live :as sut]
            [hive-knowledge.graph.emergence :as emergence]
            [hive-spi.catchup.registry :as catchup-registry]))

(deftest notify-calls-every-listener-off-thread
  (let [seen (atom [])
        caller (Thread/currentThread)
        futs (emergence/notify-synthetic-created!
              {:a (fn [id scope] (swap! seen conj [:a id scope (identical? caller (Thread/currentThread))]))
               :b (fn [id scope] (swap! seen conj [:b id scope false]))}
              "synth-1" "hive")]
    (run! deref futs)
    (is (= #{[:a "synth-1" "hive" false] [:b "synth-1" "hive" false]} (set @seen)))))

(deftest a-failing-listener-never-reaches-emergence
  (let [seen (atom 0)
        futs (emergence/notify-synthetic-created!
              {:boom (fn [_ _] (throw (ex-info "boom" {})))
               :ok   (fn [_ _] (swap! seen inc))}
              "synth-1" nil)]
    (is (= [nil 1] (sort-by some? (map deref futs))))
    (is (= 1 @seen))))

(deftest install-registers-the-listener-idempotently
  (let [before @emergence/synthetic-listeners
        had-block? (catchup-registry/registered? :kg-emerged)]
    (try
      (is (= {:listener sut/listener-id :block :kg-emerged} (sut/install!)))
      (sut/install!)
      (is (= 1 (count (filter #{sut/listener-id} (keys @emergence/synthetic-listeners)))))
      (is (catchup-registry/registered? :kg-emerged))
      (finally
        (reset! emergence/synthetic-listeners before)
        (when-not had-block? (catchup-registry/unregister-block! :kg-emerged))))))

(deftest disabled-entry-points-do-nothing
  (let [off (config/normalize nil)
        st  @sut/state]
    (is (nil? (sut/on-synthetic-created! off "synth-1" "hive")))
    (is (= {:enabled? false} (sut/post-wrap-sweep! off "hive")))
    (is (= st @sut/state))))

(deftest response-entry-id-reads-handler-responses
  (is (= "e-1" (sut/response-entry-id {:type "text" :text (json/write-str {:id "e-1" :type "principle"})})))
  (is (= "e-2" (sut/response-entry-id {:text (json/write-str {:data {:id "e-2"}})})))
  (is (nil? (sut/response-entry-id {:isError true :text (json/write-str {:id "e-1"})})))
  (is (nil? (sut/response-entry-id {:text "not json"})))
  (is (nil? (sut/response-entry-id {:text (json/write-str {:queued true})})))
  (is (nil? (sut/response-entry-id nil))))

(deftest live-ports-carry-the-durable-ledger
  (let [p (str (System/getProperty "java.io.tmpdir") "/distill-live-test-ledger.edn")]
    (is (= (ledger/file-store p)
           (:ledger (sut/live-ports (config/normalize {:ledger-path p})))))
    (is (= (ledger/file-store (ledger/default-path))
           (sut/ledger-store (config/normalize nil)))
        "no :ledger-path: the default file")))

(deftest add-args-shape
  (is (= {:type "learning" :content "c" :tags ["emerged"] :duration "short"}
         (sut/add-args {:type "learning" :title "t" :content "c" :tags ["emerged"]
                        :duration "short" :derived-from ["a"]}))))
