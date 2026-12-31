;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.distill.core-test
  "Orchestrator over stub ports (plain maps of fns over atoms; no with-redefs)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.distill.core :as sut]))

(def day-ms (* 24 60 60 1000))

(defn- synth [id n & {:as more}]
  (merge {:kg-synthetic/id id
          :kg-synthetic/type :semantic-cluster
          :kg-synthetic/scope "hive"
          :kg-synthetic/confidence 0.5
          :kg-synthetic/members (set (map #(str id "-m" %) (range n)))}
         more))

(defn- world
  "Stub ports over atoms. `answer-fn` (fn [view members]) is the crystallizer."
  [synths answer-fn & {:keys [now dead-entries write-result]
                       :or {now (* 100 day-ms) dead-entries #{}}}]
  (let [store   (atom (into {} (map (juxt :kg-synthetic/id identity)) synths))
        writes  (atom [])
        asks    (atom [])
        clock   (atom now)]
    {:store store :writes writes :asks asks :clock clock
     :ports {:crystallize     (fn [view members] (swap! asks conj (:id view)) (answer-fn view members))
             :read-synthetic  (fn [id] (get @store id))
             :read-synthetics (fn [scope] (filter #(= scope (:kg-synthetic/scope %)) (vals @store)))
             :read-entry      (fn [id] (when-not (contains? dead-entries id)
                                         {:id id :type "note" :tags ["t"] :content (str "content of " id)}))
             :write-entry!    (fn [draft] (swap! writes conj draft)
                                (if (contains? #{:none} write-result) nil (str "mem-" (count @writes))))
             :record!         (fn [id rec]
                                (swap! store update id assoc
                                       :kg-synthetic/distill-status (:status rec)
                                       :kg-synthetic/distill-reason (:reason rec)
                                       :kg-synthetic/distill-entry (:entry-id rec)))
             :clock           (fn [] @clock)}}))

(def create (constantly {:action :create :type :principle :title "T" :content "C"}))
(def refuse (constantly {:action :refuse :cause :model :reason "no shared claim"}))
(def cfg {:enabled? true :per-wrap-cap 5 :per-day-cap 50 :sweep-batch 25 :entry-duration "short"})

(deftest create-writes-one-entry-and-records
  (let [{:keys [ports writes store]} (world [(synth "s1" 3)] create)
        out (sut/crystallize-one! ports cfg "s1")]
    (is (= {:synth-id "s1" :outcome :created :entry-id "mem-1"} out))
    (is (= 1 (count @writes)))
    (let [d (first @writes)]
      (is (= "principle" (:type d)))
      (is (= ["s1-m0" "s1-m1" "s1-m2"] (:derived-from d)))
      (is (= ["emerged" "emerged-pending" "synthetic:s1" "scope:project:hive"] (:tags d))))
    (is (= :created (get-in @store ["s1" :kg-synthetic/distill-status])))
    (is (= "mem-1" (get-in @store ["s1" :kg-synthetic/distill-entry])))))

(deftest refusal-writes-nothing-and-records
  (let [{:keys [ports writes store]} (world [(synth "s1" 3)] refuse)
        out (sut/crystallize-one! ports cfg "s1")]
    (is (= :refused (:outcome out)))
    (is (empty? @writes))
    (is (= :refused (get-in @store ["s1" :kg-synthetic/distill-status])))
    (is (= "no shared claim" (get-in @store ["s1" :kg-synthetic/distill-reason])))))

(deftest malformed-port-answer-is-a-recorded-refusal
  (let [{:keys [ports writes store]} (world [(synth "s1" 3)] (constantly {:action :create :type :axiom}))
        out (sut/crystallize-one! ports cfg "s1")]
    (is (= :refused (:outcome out)))
    (is (re-find #"invalid shape" (:reason out)))
    (is (empty? @writes))
    (is (= :refused (get-in @store ["s1" :kg-synthetic/distill-status])))))

(deftest unavailable-provider-records-nothing
  (testing "a thrown port and an :unavailable refusal both leave the synthetic askable"
    (doseq [f [(fn [_ _] (throw (ex-info "provider down" {})))
               (constantly {:action :refuse :cause :unavailable :reason "no provider answered"})]]
      (let [{:keys [ports writes store]} (world [(synth "s1" 3)] f)
            out (sut/crystallize-one! ports cfg "s1")]
        (is (= :skipped (:outcome out)))
        (is (= :unavailable (:cause out)))
        (is (empty? @writes))
        (is (nil? (get-in @store ["s1" :kg-synthetic/distill-status])))))))

(deftest unavailable-provider-costs-no-cap-slot-and-stops-the-sweep
  (doseq [f [(fn [_ _] (throw (ex-info "connection refused" {})))
             (constantly {:action :refuse :cause :unavailable :reason "no synthesis model answered"})]]
    (let [{:keys [ports asks store]} (world (mapv #(synth (format "s%02d" %) 3) (range 6)) f)
          st (sut/new-state)
          r  (sut/sweep! ports cfg st "hive")]
      (is (= 1 (:asked r)) "the first unavailable answer ends the sweep")
      (is (= 1 (:skipped r)))
      (is (= 1 (count @asks)))
      (is (= {:day 100 :count 0} (:ledger @st)) "the reserved call was refunded")
      (is (= 0 (:wrap-used @st)))
      (is (every? nil? (map :kg-synthetic/distill-status (vals @store)))
          "nothing recorded, so a later sweep asks again"))))

(deftest write-without-id-records-nothing
  (let [{:keys [ports store]} (world [(synth "s1" 3)] create :write-result :none)
        out (sut/crystallize-one! ports cfg "s1")]
    (is (= :error (:outcome out)))
    (is (nil? (get-in @store ["s1" :kg-synthetic/distill-status])))))

(deftest dead-clusters-cost-nothing-and-never-block-the-sweep
  (testing "more dead clusters than the per-wrap cap rank above one live cluster"
    (let [dead  (for [i (range 7)] (synth (str "dead" i) 3 :kg-synthetic/confidence 0.9))
          dead-ids (set (mapcat :kg-synthetic/members dead))
          {:keys [ports asks store]} (world (conj (vec dead) (synth "live" 3 :kg-synthetic/confidence 0.1))
                                            create
                                            :dead-entries dead-ids)
          state (sut/new-state)
          r     (sut/sweep! ports cfg state "hive")]
      (is (= ["live"] @asks) "the live cluster is asked in the same sweep")
      (is (= 1 (:created r)))
      (is (= 7 (:skipped r)))
      (is (= 1 (:wrap-used @state)) "a skip gives its reserved call back")
      (is (every? #(= :refused (get-in @store [(str "dead" %) :kg-synthetic/distill-status]))
                  (range 7))
          "a dead cluster is recorded, so no later sweep selects it")
      (is (= 0 (:asked (sut/sweep! ports cfg state "hive")))
          "the next sweep has nothing left to ask"))))

(deftest skips-without-asking
  (let [{:keys [ports asks]} (world [(synth "done" 3 :kg-synthetic/distill-status :refused)
                                     (synth "blob" 40)
                                     (synth "dead" 3)]
                                    create
                                    :dead-entries #{"dead-m0" "dead-m1"})]
    (is (= :skipped (:outcome (sut/crystallize-one! ports cfg "done"))))
    (is (= :skipped (:outcome (sut/crystallize-one! ports cfg "blob"))))
    (is (= :skipped (:outcome (sut/crystallize-one! ports cfg "dead"))))
    (is (= :skipped (:outcome (sut/crystallize-one! ports cfg "missing"))))
    (is (empty? @asks))))

(deftest idempotent-per-synthetic
  (let [{:keys [ports writes asks]} (world [(synth "s1" 3)] create)
        st (sut/new-state)]
    (is (= :created (:outcome (sut/try-crystallize! ports cfg st "s1"))))
    (is (= :skipped (:outcome (sut/try-crystallize! ports cfg st "s1"))))
    (is (= 1 (count @writes)))
    (is (= ["s1"] @asks))))

(deftest disabled-does-nothing
  (let [{:keys [ports asks writes]} (world [(synth "s1" 3)] create)
        st (sut/new-state)
        reads (atom 0)
        ports (assoc ports :read-synthetics (fn [_] (swap! reads inc) []))]
    (is (nil? (sut/try-crystallize! ports (assoc cfg :enabled? false) st "s1")))
    (is (= {:enabled? false} (sut/sweep! ports {} st "hive")))
    (is (zero? @reads))
    (is (empty? @asks))
    (is (empty? @writes))
    (is (= (sut/empty-state) @st))))

(deftest sweep-respects-per-wrap-cap-and-batch
  (let [{:keys [ports asks]} (world (mapv #(synth (format "s%02d" %) 3) (range 12)) refuse)
        st (sut/new-state)
        r1 (sut/sweep! ports cfg st "hive")]
    (is (= {:asked 5 :refused 5 :created 0 :skipped 0 :errors 0}
           (select-keys r1 [:asked :refused :created :skipped :errors])))
    (testing "the same wrap has nothing left"
      (is (= 0 (:asked (sut/sweep! ports cfg st "hive")))))
    (testing "a new wrap asks the next five, never the refused ones again"
      (swap! st sut/begin-wrap)
      (is (= 5 (:asked (sut/sweep! ports cfg st "hive"))))
      (is (= 10 (count (distinct @asks)) (count @asks))))
    (testing "sweep-batch bounds the selection"
      (swap! st sut/begin-wrap)
      (is (= 1 (:asked (sut/sweep! ports (assoc cfg :sweep-batch 1) st "hive")))))))

(deftest per-day-cap-spans-wraps-and-rolls-at-utc-midnight
  (let [{:keys [ports clock]} (world (mapv #(synth (format "s%02d" %) 3) (range 10)) refuse)
        cfg (assoc cfg :per-day-cap 3)
        st (sut/new-state)]
    (is (= 3 (:asked (sut/sweep! ports cfg st "hive"))))
    (swap! st sut/begin-wrap)
    (is (= 0 (:asked (sut/sweep! ports cfg st "hive"))))
    (swap! clock + day-ms)
    (swap! st sut/begin-wrap)
    (is (= 3 (:asked (sut/sweep! ports cfg st "hive"))))))

(deftest reserve-pure-transitions
  (let [s (sut/empty-state)
        now (* 7 day-ms)
        r (sut/reserve s now cfg "a")]
    (is (= {:ledger {:day 7 :count 1} :wrap-used 1 :in-flight #{"a"}} r))
    (is (nil? (sut/reserve r now cfg "a")) "in flight")
    (is (nil? (sut/reserve (assoc s :wrap-used 5) now cfg "b")) "wrap cap")
    (is (= #{} (:in-flight (sut/release r "a"))))
    (is (= 0 (:wrap-used (sut/begin-wrap r))))))
