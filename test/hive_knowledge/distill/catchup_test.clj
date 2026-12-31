;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.distill.catchup-test
  "The :kg-emerged block: pure body over rows, and the bounded read through
   a stub IMemoryStore record (no with-redefs)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.distill.catchup :as sut]
            [hive-spi.memory.ports :as ports]
            [malli.core :as m]))

(def day-ms 86400000)
(def now (* 1000 day-ms))

(defn- iso [ms] (str (java.time.Instant/ofEpochMilli ms)))

(defn- row [id days-ago & {:keys [project tags members] :or {project "hive" members 3}}]
  {:id id :type "principle" :project-id project
   :created (iso (- now (* days-ago day-ms)))
   :tags (or tags ["emerged" "emerged-pending" (str "synthetic:s-" id)])
   :content (str "Title " id "\n\nbody\n\nEmerged from synthetic s-" id " (" members " members).")})

(deftest block-body-counts-filters-and-previews-newest-first
  (let [rows (concat (map #(row (str "e" %) %) (range 7))
                     [(row "other" 0 :project "elsewhere")
                      (row "decided" 0 :tags ["emerged"])])
        body (sut/block-body rows "hive" now)]
    (is (m/validate sut/Block body))
    (is (= 7 (:pending body)))
    (is (= ["e0" "e1" "e2" "e3" "e4"] (mapv :id (:entries body))))
    (is (= {:id "e2" :title "Title e2" :type "principle" :members 3 :age-days 2}
           (nth (:entries body) 2)))
    (is (not (contains? body :pending-at-least?)))
    (is (str/includes? (:hint body) "memory promote id=<id>"))))

(deftest block-body-without-project-and-floor
  (is (= 2 (:pending (sut/block-body [(row "a" 1) (row "b" 1 :project "x")] nil now))))
  (is (true? (:pending-at-least? (sut/block-body (map #(row (str %) 1) (range sut/read-limit)) nil now))))
  (is (= {:pending 0 :entries [] :hint sut/hint} (sut/block-body [] "hive" now))))

(deftest entry->preview-tolerates-odd-rows
  (is (= {:id "x" :title "" :type nil :members 0 :age-days nil}
         (sut/entry->preview {:id "x"} now))))

(defrecord StubStore [rows asked]
  ports/IMemoryStore
  (add-entry! [_ _] nil)
  (get-entry [_ _] nil)
  (update-entry! [_ _ _] nil)
  (query-entries [_ opts] (swap! asked conj opts) rows))

(deftest pending-rows-is-one-bounded-tag-read
  (let [asked (atom [])
        store (->StubStore [(row "a" 1)] asked)]
    (is (= 1 (count (sut/pending-rows store))))
    (is (= [{:tags ["emerged-pending"] :limit sut/read-limit}] @asked)))
  (is (= [] (sut/pending-rows nil)))
  (is (= [] (sut/pending-rows (->StubStore {:success? false :error :circuit-open} (atom []))))))

(deftest block-shape
  (is (= :kg-emerged (:block/id sut/block)))
  (is (= 46 (:block/order sut/block)))
  (is (contains? (get-in sut/block [:block/cache :drop-tags]) "emerged-pending")))
