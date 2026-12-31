;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.memory.anchors-test
  "IMemoryAnchors provider through its edge port. A stub IAnchorEdges records
   every call, so these tests assert the one-round-trip read, the scope
   narrowing, the absent-target contract and the idempotent, durable write
   without a KG."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest is testing]]
            [hive-contracts.ports :as p]
            [hive-knowledge.memory.anchors :as sut]))

(defn- edge [from to & {:keys [relation confidence scope]
                        :or {relation :applies-to}}]
  (cond-> {:kg-edge/from from :kg-edge/to to :kg-edge/relation relation}
    confidence (assoc :kg-edge/confidence confidence)
    scope (assoc :kg-edge/scope scope)))

;; The stub's -add-edges! answers the count it persisted, which is the durable
;; count the host returns. `rejects` holds ids the store refuses, so the
;; batch-rejected-then-per-edge-retried path is exercisable.
(defrecord StubEdges [edges calls rejects]
  sut/IAnchorEdges
  (-edges-to [_ targets scope]
    (swap! calls conj [:edges-to (vec targets) scope])
    (let [matching (cond->> @edges
                     scope (filter #(= scope (:kg-edge/scope %))))]
      (select-keys (group-by :kg-edge/to matching) targets)))
  (-add-edges! [_ es]
    (swap! calls conj [:add-edges (vec es)])
    (when (some #(contains? @rejects (:from %)) es)
      (throw (ex-info "invalid edge in batch" {:batch es})))
    (swap! edges into (map (fn [e] (edge (:from e) (:to e) :relation (:relation e))) es))
    (count es)))

(defn- stub
  ([] (->StubEdges (atom []) (atom []) (atom #{})))
  ([& edges] (->StubEdges (atom (vec edges)) (atom []) (atom #{}))))

(def ^:private file-a "/repo/src/a.clj")
(def ^:private qn-b "a.b/c")

(deftest anchors-for-is-one-batched-read
  (let [s (stub (edge "m1" file-a) (edge "m2" qn-b))
        res (p/anchors-for (sut/->memory-anchors s) {:targets [file-a qn-b file-a]})]
    (is (= [[:edges-to [file-a qn-b] nil]] @(:calls s)) "one round trip, targets deduped")
    (is (= {:anchors {file-a [{:id "m1" :target file-a :relation :applies-to}]
                      qn-b   [{:id "m2" :target qn-b :relation :applies-to}]}}
           res))))

(deftest missing-targets-are-absent-not-empty
  (let [s (stub (edge "m1" file-a) (edge "m9" "/other" :relation :relates))]
    (testing "a target with no anchor has no key"
      (is (= {:anchors {file-a [{:id "m1" :target file-a :relation :applies-to}]}}
             (p/anchors-for (sut/->memory-anchors s) {:targets [file-a "/nothing"]}))))
    (testing "a non-anchor relation does not count"
      (is (= {:anchors {}} (p/anchors-for (sut/->memory-anchors s) {:targets ["/other"]}))))
    (testing "no targets: no read at all"
      (let [s2 (stub)]
        (is (= {:anchors {}} (p/anchors-for (sut/->memory-anchors s2) {:targets []})))
        (is (empty? @(:calls s2)))))))

(deftest the-query-scope-narrows-the-read
  (let [s (stub (edge "m1" file-a :scope "s1")
                (edge "m2" file-a :scope "s2")
                (edge "m3" file-a))]
    (testing ":scope reaches the store as the read's scope argument"
      (is (= {:anchors {file-a [{:id "m1" :target file-a :relation :applies-to}]}}
             (p/anchors-for (sut/->memory-anchors s) {:targets [file-a] :scope "s1"})))
      (is (= [[:edges-to [file-a] "s1"]] @(:calls s))))
    (testing "no :scope reads every scope"
      (is (= #{"m1" "m2" "m3"}
             (set (map :id (get-in (p/anchors-for (sut/->memory-anchors s)
                                                  {:targets [file-a]})
                                   [:anchors file-a]))))))))

(deftest limit-cuts-rows-and-flags-truncation
  (let [s (stub (edge "lo" file-a :confidence 0.2) (edge "hi" file-a :confidence 0.9)
                (edge "mid" file-a :confidence 0.5))
        res (p/anchors-for (sut/->memory-anchors s) {:targets [file-a] :limit 2})]
    (is (= ["hi" "mid"] (mapv :id (get-in res [:anchors file-a]))) "highest confidence first")
    (is (true? (:truncated? res)))))

(deftest a-failing-store-degrades-never-throws
  (let [boom (reify sut/IAnchorEdges
               (-edges-to [_ _ _] (throw (ex-info "store down" {})))
               (-add-edges! [_ _] (throw (ex-info "store down" {}))))
        provider (sut/->memory-anchors boom)]
    (is (= {:anchors {}} (p/anchors-for provider {:targets [file-a]})))
    (is (= {:written 0 :skipped 1} (p/anchor-write! provider [{:id "m1" :target file-a}])))))

(deftest anchor-write-is-idempotent-and-one-transaction
  (let [s (stub (edge "m1" file-a))
        provider (sut/->memory-anchors s)
        batch [{:id "m1" :target file-a} {:id "m2" :target file-a}
               {:id "m2" :target file-a} {:id "m3" :target qn-b}]]
    (is (= {:written 2 :skipped 2} (p/anchor-write! provider batch))
        "m1 already present, the m2 duplicate counted once")
    (is (= [[:add-edges [{:from "m2" :to file-a :relation :applies-to :source-type :automated}
                         {:from "m3" :to qn-b :relation :applies-to :source-type :automated}]]]
           (filter (fn [[op]] (= :add-edges op)) @(:calls s)))
        "both missing anchors in ONE transaction, not one call each")
    (testing "re-running the same batch writes nothing"
      (is (= {:written 0 :skipped 4} (p/anchor-write! provider batch))))))

(deftest a-refused-edge-does-not-take-its-batch-mates-with-it
  (let [s (stub)
        _ (swap! (:rejects s) conj "bad")
        ;; "bad" poisons the whole synchronous batch; the provider retries each
        ;; edge on its own, so the two good anchors still land.
        res (p/anchor-write! (sut/->memory-anchors s) [{:id "m1" :target file-a}
                                                       {:id "bad" :target file-a}
                                                       {:id "m2" :target qn-b}])]
    (is (= {:written 2 :skipped 1} res) ":written counts what actually landed")
    (is (= #{"m1" "m2"} (set (map :kg-edge/from @(:edges s)))))))

(deftest a-failed-edge-write-is-not-counted
  (let [refusing (reify sut/IAnchorEdges
                   (-edges-to [_ _ _] {})
                   (-add-edges! [_ _] {:error :host/absent}))]
    (is (= {:written 0 :skipped 1}
           (p/anchor-write! (sut/->memory-anchors refusing) [{:id "m1" :target file-a}])))))

(deftest an-earlier-edge-survives-a-later-failure
  ;; The outer catch used to report {:written 0} after earlier edges were
  ;; already durable. Per-edge catching means the count follows the writes.
  (let [stored (atom [])
        provider (sut/->memory-anchors
                  (reify sut/IAnchorEdges
                    (-edges-to [_ _ _] {})
                    (-add-edges! [_ es]
                      (if (some #(= "bad" (:from %)) es)
                        (throw (ex-info "invalid" {}))
                        (do (swap! stored into es) (count es))))))]
    (is (= {:written 1 :skipped 1}
           (p/anchor-write! provider [{:id "ok" :target file-a}
                                      {:id "bad" :target file-a}])))
    (is (= ["ok"] (map :from @stored)))))

(deftest a-mid-transaction-failure-does-not-double-write
  ;; A throw can land AFTER a prefix is durable, not only at validation. The
  ;; fallback re-reads, so the already-stored prefix is counted once and never
  ;; re-sent.
  (let [stored (atom [])
        adds (atom 0)
        as-anchor (fn [e] (-> e
                              (assoc :kg-edge/from (:from e) :kg-edge/to (:to e))
                              (set/rename-keys {:relation :kg-edge/relation})))
        provider (sut/->memory-anchors
                  (reify sut/IAnchorEdges
                    ;; the store reads back in edge shape, as the host does
                    (-edges-to [_ targets _]
                      (select-keys (group-by :kg-edge/to (map as-anchor @stored)) targets))
                    (-add-edges! [_ es]
                      (swap! adds inc)
                      ;; the batch commits its valid prefix, then throws
                      (swap! stored into (filter #(not= "bad" (:from %)) es))
                      (when (some #(= "bad" (:from %)) es)
                        (throw (ex-info "threw after the write" {})))
                      (count es))))]
    (is (= {:written 2 :skipped 1}
           (p/anchor-write! provider [{:id "a" :target file-a}
                                      {:id "bad" :target file-a}
                                      {:id "b" :target file-a}])))
    (is (= ["a" "b"] (map :from @stored)) "no duplicate rows")
    (is (= 2 @adds) "one doomed batch, then one retry — the landed prefix is not re-sent")))

