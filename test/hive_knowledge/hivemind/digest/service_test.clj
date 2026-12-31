(ns hive-knowledge.hivemind.digest.service-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.hivemind.digest.adapters :as adapters]
            [hive-knowledge.hivemind.digest.ports :as ports]
            [hive-knowledge.hivemind.digest.service :as service]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; ---------------------------------------------------------------------------
;; Test adapters: the same ports, deterministic

(defrecord FixedClock [t]
  ports/IClock
  (now-ms [_] @t))

(defrecord StaticConfig [cfg]
  ports/IConfigSource
  (current-config [_] cfg))

(defrecord MapMemo [m]
  ports/IMemo
  (recall [_ k] (get @m k))
  (remember! [_ k v] (swap! m assoc k v) v))

(defrecord ManualScheduler [jobs open verdict]
  ports/IScheduler
  (schedule! [_ f]
    (if (and @open (= :queued verdict))
      (do (swap! jobs conj f) :queued)
      :rejected))
  (call-within [_ _ f] (f))
  (open? [_] @open)
  (shutdown! [_] (reset! open false) nil))

(defn- run-jobs! [{:keys [jobs]}]
  (let [[fs _] (reset-vals! jobs [])]
    (doseq [f fs] (f))))

(defrecord CountingDigester [calls reply]
  ports/ITerminalDigester
  (digest-terminal [_ agent-id _ _]
    (swap! calls inc)
    (reply agent-id)))

(defrecord StubSource [digester]
  ports/IDigesterSource
  (digester-for [_ _] digester)
  (available? [_ _] (some? digester)))

(def long-report (str/join " " (repeat 80 "word")))

(def rows
  [{:a "ling-1" :e "started" :m "go" :ts 1}
   {:a "ling-1" :e "completed" :m long-report :ts 2}])

(def ctx {:reader "coordinator-p1" :project-id "p1" :session-id "coordinator"})

(defn- svc
  ([] (svc {}))
  ([{:keys [verdict] :or {verdict :queued} :as opts}]
   (let [calls (atom 0)
         digester (if (contains? opts :digester)
                    (:digester opts)
                    (->CountingDigester calls (fn [a] (str "digest of " a))))
         scheduler (->ManualScheduler (atom []) (atom true) verdict)]
     {:calls calls
      :scheduler scheduler
      :service (service/digest-service
                {:config (->StaticConfig {:enabled? true :max-words 10})
                 :digesters (->StubSource digester)
                 :memo (->MapMemo (atom {}))
                 :scheduler scheduler
                 :clock (->FixedClock (atom 100))})})))

;; ---------------------------------------------------------------------------

(deftest a-long-terminal-ships-folded-and-clipped-then-its-digest-arrives-once
  (let [{:keys [service scheduler calls]} (svc)
        out (ports/transform-rows service rows ctx)]
    (testing "the read gets stage 1 immediately: folded and clipped, no model call"
      (is (= 1 (count out)))
      (is (= 2 (:n (first out))))
      (is (= 70 (:clip (first out))))
      (is (zero? @calls)))
    (run-jobs! scheduler)
    (is (= 1 @calls))
    (is (= [{:a "ling-1" :m "digest of ling-1" :since 1 :project "p1"}]
           (ports/take-digests service "coordinator" 4 10000)))
    (is (nil? (ports/take-digests service "coordinator" 4 10000)) "handed out once")))

(deftest a-memoised-digest-applies-on-the-read-itself
  (let [{:keys [service scheduler]} (svc)]
    (ports/transform-rows service rows ctx)
    (run-jobs! scheduler)
    (ports/take-digests service "coordinator" 4 10000)
    (let [[row] (ports/transform-rows service rows ctx)]
      (is (= "digest of ling-1" (:m row)))
      (is (true? (:dg row))))
    (is (empty? @(:jobs scheduler)) "nothing is scheduled for a memo hit")))

(deftest a-job-that-runs-after-stop-never-calls-the-model
  (let [{:keys [service scheduler calls]} (svc)]
    (ports/transform-rows service rows ctx)
    (ports/stop! service)
    (run-jobs! scheduler)
    (is (zero? @calls))
    (is (zero? (service/pending-count service)))))

(deftest a-rejected-schedule-leaves-nothing-pending
  (let [{:keys [service]} (svc {:verdict :rejected})]
    (ports/transform-rows service rows ctx)
    (is (zero? (service/pending-count service)))))

(deftest no-digester-means-nothing-is-scheduled
  (let [{:keys [service scheduler]} (svc {:digester nil})]
    (is (= 1 (count (ports/transform-rows service rows ctx))))
    (is (empty? @(:jobs scheduler)))))

(deftest a-failing-model-call-is-abandoned
  (let [{:keys [service scheduler]}
        (svc {:digester (->CountingDigester (atom 0) (fn [_] (throw (ex-info "provider down" {}))))})]
    (ports/transform-rows service rows ctx)
    (run-jobs! scheduler)
    (is (zero? (service/pending-count service)))
    (is (nil? (ports/take-digests service "coordinator" 4 10000)))))

(deftest short-rows-pass-through-untouched
  (let [{:keys [service scheduler]} (svc)
        short-rows [{:a "l" :e "progress" :m "hi" :ts 1}]]
    (is (= short-rows (ports/transform-rows service short-rows ctx)))
    (is (empty? @(:jobs scheduler)))))

(deftest a-blocking-model-never-holds-the-read
  (let [gate (promise)
        blocking (reify ports/ITerminalDigester
                   (digest-terminal [_ _ _ _] @gate "late"))
        scheduler (adapters/pool-scheduler {:workers 1 :queue-cap 2 :call-threads 1})
        service (service/digest-service
                 {:config (->StaticConfig {:enabled? true :max-words 10 :timeout-ms 5000})
                  :digesters (->StubSource blocking)
                  :memo (->MapMemo (atom {}))
                  :scheduler scheduler
                  :clock (adapters/->SystemClock)})]
    (try
      (let [t0 (System/nanoTime)
            out (ports/transform-rows service rows ctx)
            ms (/ (- (System/nanoTime) t0) 1e6)]
        (is (< ms 100) "the read returned while the model call is still blocked")
        (is (= 1 (count out))))
      (finally
        (deliver gate :release)
        (ports/stop! service)))))

(deftest caller-of-prefers-the-session-id
  (is (= "sess" (service/caller-of {:session-id "sess" :reader "x-p" :project-id "p"})))
  (is (= "x" (service/caller-of {:reader "x-p" :project-id "p"})))
  (is (= "coordinator" (service/caller-of {}))))
