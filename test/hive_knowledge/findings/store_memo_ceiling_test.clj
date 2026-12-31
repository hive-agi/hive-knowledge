;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.findings.store-memo-ceiling-test
  "The memo's hard ceiling holds after EVERY writer, not only `remember!`: a
   writer that re-creates a fingerprint an eviction dropped (`mark-opening!`,
   `adopt-card!`) must not leave the memo past `memo-hard-max`, even when the
   last pass ran at the same instant."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-knowledge.findings.store :as fs]
            [hive-knowledge.findings.store-test :as st]))

(use-fixtures :each (fn [t] (#'fs/reset-memo!) (t) (#'fs/reset-memo!)))

(defn- memo [] @@#'fs/memo)

(defn- fill-to-hard-max!
  "Exactly `memo-hard-max` young entries (none past the retention bound, so
   only the hard stage can drop them). LAST-PASS, when given, is the time of
   the previous eviction pass (the :evicted-at metadata)."
  ([] (fill-to-hard-max! nil))
  ([last-pass]
   (reset! @#'fs/memo
           (cond-> (into {} (map (fn [i] [(str "full-" i) {:at (+ 1000 i) :entry {:id (str "e" i)}}]))
                         (range fs/memo-hard-max))
             last-pass (with-meta {:evicted-at last-pass})))
   (is (= fs/memo-hard-max (count (memo))) "the memo sits at its hard ceiling")))

(defn- ceiling-holds [what]
  (is (<= (count (memo)) fs/memo-hard-max)
      (str "the ceiling holds after " what ", was " (count (memo)))))

(deftest t-mark-opening-on-a-dropped-fingerprint-keeps-the-ceiling
  (with-redefs [fs/memo-max 6 fs/memo-hard-max 10 fs/memo-evict-interval-ms 1]
    (let [now 5000]
      (testing "a pass is due"
        (fill-to-hard-max!)
        (#'fs/mark-opening! "dropped-fp" now "tok")
        (ceiling-holds "a re-created mark")
        (is (= "tok" (get-in (memo) ["dropped-fp" :opening :token]))
            "the re-created mark itself is kept")
        (is (number? (get-in (memo) ["dropped-fp" :at]))))
      (testing "the last pass ran at the same instant, as `remember!` just did in open-finding!"
        (fill-to-hard-max! now)
        (#'fs/mark-opening! "dropped-fp" now "tok")
        (ceiling-holds "a re-created mark inside the eviction interval")
        (is (= "tok" (get-in (memo) ["dropped-fp" :opening :token])))))))

(deftest t-adopt-card-on-a-dropped-fingerprint-keeps-the-ceiling
  (with-redefs [fs/memo-max 6 fs/memo-hard-max 10 fs/memo-evict-interval-ms 1]
    (let [now 5000
          opts {:now-fn (constantly now)}]
      (doseq [last-pass [nil now]]
        (testing (str "last pass " (pr-str last-pass))
          (fill-to-hard-max! last-pass)
          ;; an empty store: the link half cannot write, so no `remember!`
          ;; runs after the adoption to bring the memo back under its ceiling
          (let [r (#'fs/adopt-card! (st/stub-store) "dropped-fp" "card-9" opts "tok")]
            (is (= :findings/card-link-failed (get-in r [:card-error :error])) (pr-str r)))
          (ceiling-holds "an adopted card")
          (is (= "card-9" (get-in (memo) ["dropped-fp" :card-id]))
              "the adopted card id is kept")
          (is (false? (get-in (memo) ["dropped-fp" :card-linked?])))
          (is (number? (get-in (memo) ["dropped-fp" :at]))))))))

(deftest t-remember-card-keeps-the-ceiling
  (with-redefs [fs/memo-max 6 fs/memo-hard-max 10 fs/memo-evict-interval-ms 1]
    (let [now 5000]
      (testing "with the live token on a memo at its ceiling"
        (fill-to-hard-max! now)
        (swap! @#'fs/memo (fn [m] (-> m (dissoc "full-0")
                                      (assoc "live-fp" {:at now :opening {:token "live" :at now}}))))
        (is (true? (#'fs/remember-card! "live-fp" now "live" "card-7")))
        (ceiling-holds "remember-card!")
        (is (= "card-7" (get-in (memo) ["live-fp" :card-id]))))
      (testing "after an eviction dropped the fingerprint it writes nothing"
        (fill-to-hard-max! now)
        (is (false? (#'fs/remember-card! "gone-fp" now "tok" "card-8")))
        (is (= fs/memo-hard-max (count (memo))))
        (is (not (contains? (memo) "gone-fp")))))))

(deftest t-remember-inside-the-eviction-interval-keeps-the-ceiling
  ;; the interval gate throttles the ORDINARY pass; it must not let a write
  ;; land past the hard ceiling because the previous pass was this instant
  (with-redefs [fs/memo-max 6 fs/memo-hard-max 10 fs/memo-evict-interval-ms 1]
    (let [now 5000]
      (fill-to-hard-max! now)
      (#'fs/remember! "new-fp" now {:id "e-new" :tags []} nil)
      (ceiling-holds "a remember! in the same instant as the last pass")
      (is (contains? (memo) "new-fp") "the newest entry is the one kept"))))

(deftest t-clear-mark-on-a-fingerprint-at-the-ceiling-keeps-it
  ;; `clear-mark!` also goes through `ensure-at`: the memo must not pass its
  ;; ceiling whatever it writes
  (with-redefs [fs/memo-max 6 fs/memo-hard-max 10 fs/memo-evict-interval-ms 1]
    (let [now 5000]
      (fill-to-hard-max! now)
      (swap! @#'fs/memo assoc "marked-fp" {:at now :opening {:token "tok" :at now}})
      (#'fs/clear-mark! "marked-fp" now "tok")
      (ceiling-holds "a cleared mark")
      (is (contains? (memo) "marked-fp") "the entry written is the one kept")
      (is (nil? (get-in (memo) ["marked-fp" :opening])) "its mark is gone"))))

(deftest t-the-entry-being-written-is-never-the-one-the-ceiling-drops
  ;; remember-card! writes onto an entry remembered back in phase 1, older
  ;; than the entries written since: the hard stage must not drop the card id
  ;; it is recording in the same swap
  (with-redefs [fs/memo-max 6 fs/memo-hard-max 10 fs/memo-evict-interval-ms 1]
    (let [now 5000]
      (fill-to-hard-max!)
      (swap! @#'fs/memo assoc "old-fp" {:at 1 :opening {:token "live" :at now}})
      (is (true? (#'fs/remember-card! "old-fp" now "live" "card-5")))
      (ceiling-holds "remember-card! on the oldest entry")
      (is (= "card-5" (get-in (memo) ["old-fp" :card-id]))
          "the card id just recorded survives the pass"))))
