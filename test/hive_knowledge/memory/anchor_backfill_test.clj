;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.memory.anchor-backfill-test
  "B1 backfill over injected sources: a stub memory listing, stub gate
   lookups and a recording IAnchorEdges. No host, no KG, no carto."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.memory.anchor-backfill :as sut]
            [hive-knowledge.memory.anchors :as anchors]))

;; =============================================================================
;; Stubs
;; =============================================================================

(defrecord StubEdges [edges calls]
  anchors/IAnchorEdges
  (-edges-to [_ targets _scope]
    (swap! calls conj [:edges-to (vec targets)])
    (select-keys (group-by :kg-edge/to @edges) targets))
  (-add-edges! [_ es]
    (swap! calls conj [:add-edges (count es)])
    (swap! edges into (map (fn [e] {:kg-edge/from (:from e) :kg-edge/to (:to e)
                                    :kg-edge/relation (:relation e)}))
           es)
    (count es)))

(defn- stub-edges [& existing] (->StubEdges (atom (vec existing)) (atom [])))

(def ^:private on-disk #{"/p/proj/src/a/b.clj" "/p/proj/src/a/c.clj" "/p/proj/README.md"
                         "/p/other/src/x.clj"})
(def ^:private indexed #{"/p/proj/src/a/b.clj" "/p/proj/src/a/c.clj" "/p/other/src/x.clj"})
(def ^:private qns {"a.b/run!" "/p/proj/src/a/b.clj"
                    "a.c/gone" "/p/proj/src/a/deleted.clj"})

(defn- sources [entries edges]
  (let [reads (atom [])]
    {:reads reads
     :entry-ids (fn [] (map :id entries))
     :get-entries (fn [ids] (swap! reads conj (vec ids)) (filter (comp (set ids) :id) entries))
     :edges edges
     :project-root {"proj" "/p/proj"}
     :exists? on-disk
     :carto-file? indexed
     :resolve-qn qns}))

(def ^:private entries
  [{:id "m1" :type "decision" :project-id "proj"
    :content "Fixed in /p/proj/src/a/b.clj, see a.b/run! and src/a/c.clj."}
   {:id "m2" :type "note" :project-id "proj"
    :content "Mentions /p/proj/README.md (not indexed), /nope/x.clj and a.c/gone."}
   {:id "m3" :type "ingestion" :project-id "proj" :content "/p/proj/src/a/b.clj"}
   {:id "m4" :type :convention :project-id "elsewhere"
    :content "relative src/a/c.clj with no known root; absolute /p/other/src/x.clj."}
   {:id "m5" :type "note" :project-id "proj" :content nil}])

;; =============================================================================
;; Extraction
;; =============================================================================

(deftest extract-refs-finds-paths-and-qns-in-order
  (is (= [{:kind :abs-path :ref "/p/proj/src/a/b.clj"}
          {:kind :qn :ref "a.b/run!"}
          {:kind :rel-path :ref "src/a/c.clj"}]
         (sut/extract-refs (:content (first entries)))))
  (testing "duplicates collapse, trailing punctuation is not part of a qn"
    (is (= [{:kind :qn :ref "hive.x/f"}]
           (sut/extract-refs "hive.x/f. Again hive.x/f"))))
  (testing "urls, template vars and maven coordinates' hosts are not paths"
    (is (= [] (sut/extract-refs "https://forge1.example.com/a/b.clj $m5 http://x.org/p/q.clj"))))
  (testing "non-string content has no refs"
    (is (= [] (sut/extract-refs nil)))))

;; =============================================================================
;; Gates
;; =============================================================================

(deftest both-gates-must-hold
  (let [src (sources [] (stub-edges))]
    (is (= "/p/proj/src/a/b.clj" (sut/gate-ref src "proj" {:kind :abs-path :ref "/p/proj/src/a/b.clj"})))
    (is (nil? (sut/gate-ref src "proj" {:kind :abs-path :ref "/p/proj/README.md"}))
        "on disk but not indexed by carto")
    (is (nil? (sut/gate-ref src "proj" {:kind :abs-path :ref "/nope/x.clj"}))
        "not on disk")
    (is (= "/p/proj/src/a/c.clj" (sut/gate-ref src "proj" {:kind :rel-path :ref "src/a/c.clj"}))
        "a relative path is joined onto the entry's project root")
    (is (nil? (sut/gate-ref src "elsewhere" {:kind :rel-path :ref "src/a/c.clj"}))
        "no root, no anchor")
    (is (= "a.b/run!" (sut/gate-ref src nil {:kind :qn :ref "a.b/run!"}))
        "a resolving qn anchors as the raw qn")
    (is (nil? (sut/gate-ref src nil {:kind :qn :ref "a.c/gone"}))
        "a qn whose file is gone does not anchor")
    (is (nil? (sut/gate-ref src nil {:kind :qn :ref "org.clojure/clojure"})))))

(deftest entry-anchors-per-entry
  (let [src (sources [] (stub-edges))]
    (is (= [{:id "m1" :target "/p/proj/src/a/b.clj"}
            {:id "m1" :target "a.b/run!"}
            {:id "m1" :target "/p/proj/src/a/c.clj"}]
           (sut/entry-anchors src (nth entries 0))))
    (is (= [] (sut/entry-anchors src (nth entries 1))))
    (is (= [] (sut/entry-anchors src (nth entries 2))) "ingestion is skipped")
    (is (= [{:id "m4" :target "/p/other/src/x.clj"}] (sut/entry-anchors src (nth entries 3))))
    (is (= [] (sut/entry-anchors src (nth entries 4))) "no content")))

;; =============================================================================
;; Runs
;; =============================================================================

(defn- tmp-cursor []
  (let [f (java.io.File/createTempFile "anchor-backfill" ".edn")]
    (.delete f)
    (.deleteOnExit f)
    (str f)))

(deftest dry-run-writes-nothing-and-counts-only-new
  (let [edges (stub-edges {:kg-edge/from "m1" :kg-edge/to "a.b/run!" :kg-edge/relation :applies-to})
        cursor (tmp-cursor)
        report (sut/run! (sources entries edges) {:batch-size 2 :cursor-file cursor})]
    (is (true? (:dry-run? report)) "dry run is the default")
    (is (= {:ids-total 5 :entries-read 5 :entries-anchored 2 :anchors 4
            :distinct-targets 4 :would-write 3 :done? true :batches 3}
           (select-keys report [:ids-total :entries-read :entries-anchored :anchors
                                :distinct-targets :would-write :done? :batches])))
    (is (not-any? #(= :add-edges (first %)) @(:calls edges)) "no edge write")
    (is (not (.exists (io/file cursor))) "no cursor write")))

(deftest real-run-is-idempotent
  (let [edges (stub-edges {:kg-edge/from "m1" :kg-edge/to "a.b/run!" :kg-edge/relation :applies-to})
        src (sources entries edges)
        first-run (sut/run! src {:dry-run? false :batch-size 2})
        second-run (sut/run! src {:dry-run? false :batch-size 2})]
    (is (= 3 (:written first-run)))
    (is (= 0 (:written second-run)) "a re-run adds nothing")
    (is (= 4 (count @(:edges edges))))
    (is (= 0 (:would-write (sut/run! src {}))) "and a dry run after it finds nothing to add")))

(deftest a-run-resumes-from-its-cursor
  (let [edges (stub-edges)
        src (sources entries edges)
        cursor (tmp-cursor)
        partial-run (sut/run! src {:dry-run? false :batch-size 2 :max-batches 1 :cursor-file cursor})]
    (is (= {:start 0 :next 2 :done? false :written 3}
           (select-keys partial-run [:start :next :done? :written])))
    (is (= {:next 2 :ids-count 5} (sut/read-cursor cursor)))
    (reset! (:reads src) [])
    (let [rest-run (sut/run! src {:dry-run? false :batch-size 2 :cursor-file cursor})]
      (is (= {:start 2 :next 5 :done? true :written 1}
             (select-keys rest-run [:start :next :done? :written])))
      (is (= [["m3" "m4"] ["m5"]] @(:reads src)) "the finished batch is not read again"))
    (testing "a cursor for a different listing is ignored"
      (spit cursor (pr-str {:next 4 :ids-count 99}))
      (is (zero? (:start (sut/run! src {:dry-run? false :batch-size 2 :cursor-file cursor})))))))
