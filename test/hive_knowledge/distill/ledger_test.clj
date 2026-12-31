;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.distill.ledger-test
  "The per-day ledger port: pure disk shape and merge, both adapters, and
   the orchestrator spending through the port so a restart (a fresh state
   atom over the same store) keeps the per-day count. Stub ports, no
   with-redefs; file adapters write under a temp dir only."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.distill.core :as core]
            [hive-knowledge.distill.ledger :as sut]))

(def day-ms (* 24 60 60 1000))

(defn- temp-path []
  (let [d (.toFile (java.nio.file.Files/createTempDirectory
                    "distill-ledger-test" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (.deleteOnExit d)
    (str (io/file d "nested" "distill-ledger.edn"))))

(deftest disk-shape-is-the-utc-date
  (let [day (quot 1796606481884 day-ms)]
    (is (= {:utc-date "2026-12-07" :count 3} (sut/->disk {:day day :count 3})))
    (is (= {:day day :count 3} (sut/<-disk {:utc-date "2026-12-07" :count 3})))
    (is (= "2026-12-07" (sut/utc-date 1796606481884)))
    (is (= "1970-01-01" (sut/utc-date (dec day-ms))))
    (is (= "1970-01-02" (sut/utc-date day-ms)) "the day turns at UTC midnight"))
  (testing "a malformed file value loads as no spend"
    (is (nil? (sut/<-disk nil)))
    (is (nil? (sut/<-disk {:utc-date "not a date" :count 1})))
    (is (nil? (sut/<-disk {:utc-date "2026-12-07" :count -1})))))

(deftest merge-keeps-the-higher-count-of-today
  (let [now (* 10 day-ms)]
    (is (= {:day 10 :count 4} (sut/merge-ledgers {:day 10 :count 4} {:day 10 :count 2} now)))
    (is (= {:day 10 :count 4} (sut/merge-ledgers {:day 10 :count 1} {:day 10 :count 4} now)))
    (is (= {:day 10 :count 0} (sut/merge-ledgers {:day 9 :count 50} {:day 9 :count 50} now))
        "yesterday's spend is not today's")
    (is (= {:day 10 :count 0} (sut/merge-ledgers nil nil now)))))

(deftest memory-and-file-adapters-round-trip
  (doseq [store [(sut/memory-store) (sut/file-store (temp-path))]]
    (is (nil? (sut/load-ledger store)) "a fresh store holds no spend")
    (sut/save-ledger! store {:day 20000 :count 7})
    (is (= {:day 20000 :count 7} (sut/load-ledger store)))
    (sut/save-ledger! store {:day 20000 :count 8})
    (is (= {:day 20000 :count 8} (sut/load-ledger store)))))

(deftest file-adapter-tolerates-a-corrupt-file
  (let [p (temp-path)]
    (io/make-parents p)
    (spit p "{:utc-date \"2026-12-07\" :count")
    (is (nil? (sut/load-ledger (sut/file-store p))))
    (spit p "{:utc-date \"2026-12-07\" :count 2}")
    (is (= 2 (:count (sut/load-ledger (sut/file-store p)))))))

;; --- orchestrator over the port ---------------------------------------------

(defn- synth [id]
  {:kg-synthetic/id id :kg-synthetic/type :semantic-cluster :kg-synthetic/scope "hive"
   :kg-synthetic/confidence 0.5 :kg-synthetic/members #{(str id "-a") (str id "-b")}})

(defn- ports [store clock synths & {:keys [dead]}]
  (let [db (atom (into {} (map (juxt :kg-synthetic/id identity)) synths))]
    {:ledger          store
     :crystallize     (constantly {:action :refuse :cause :model :reason "no"})
     :read-synthetic  #(get @db %)
     :read-synthetics (fn [_] (vals @db))
     :read-entry      (fn [id] (when-not (contains? (set dead) id) {:id id :type "note" :tags [] :content "c"}))
     :write-entry!    (constantly nil)
     :record!         (fn [id rec] (swap! db update id assoc :kg-synthetic/distill-status (:status rec)))
     :clock           #(deref clock)}))

(def cfg {:enabled? true :per-wrap-cap 50 :per-day-cap 3 :sweep-batch 25})

(deftest per-day-cap-survives-a-restart
  (doseq [mk-store [sut/memory-store #(sut/file-store (temp-path))]]
    (let [store (mk-store)
          clock (atom (+ (* 30 day-ms) 1000))
          synths (mapv #(synth (format "s%02d" %)) (range 10))
          p (ports store clock synths)]
      (is (= 2 (:asked (core/sweep! p (assoc cfg :sweep-batch 2) (core/new-state) "hive"))))
      (is (= {:day 30 :count 2} (sut/load-ledger store)) "each spend is stored")
      (testing "a fresh state (a restart) reads the stored count and stops at the cap"
        (is (= 1 (:asked (core/sweep! p cfg (core/new-state) "hive"))))
        (is (= 0 (:asked (core/sweep! p cfg (core/new-state) "hive"))))
        (is (= {:day 30 :count 3} (sut/load-ledger store))))
      (testing "the next UTC day starts at zero"
        (swap! clock + day-ms)
        (is (= 3 (:asked (core/sweep! p cfg (core/new-state) "hive"))))
        (is (= {:day 31 :count 3} (sut/load-ledger store)))))))

(deftest a-skipped-cluster-costs-nothing-in-the-store
  (let [store (sut/memory-store)
        clock (atom (* 40 day-ms))
        p (ports store clock [(synth "dead")] :dead #{"dead-a" "dead-b"})
        out (core/try-crystallize! p cfg (core/new-state) "dead")]
    (is (= :skipped (:outcome out)))
    (is (= {:day 40 :count 0} (sut/load-ledger store)) "the refund is stored too")))

(deftest a-failing-store-never-blocks-the-loop
  (let [boom (reify sut/ILedgerStore
               (load-ledger [_] (throw (ex-info "disk gone" {})))
               (save-ledger! [_ _] (throw (ex-info "disk gone" {}))))
        p (ports boom (atom (* 50 day-ms)) [(synth "s1")])]
    (is (= :refused (:outcome (core/try-crystallize! p cfg (core/new-state) "s1"))))))
