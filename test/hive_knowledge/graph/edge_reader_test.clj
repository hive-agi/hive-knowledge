(ns hive-knowledge.graph.edge-reader-test
  "The gate for bounded KG reads: every edge read this addon makes names a
   scope, a limit, or seeds. A recording IEdgeReader stands in for the host,
   so each test asserts WHAT was asked of the store, not only what came back."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.crystal.hooks :as hooks]
            [hive-knowledge.enrichment.envelope]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph.digest :as digest]
            [hive-knowledge.graph.edge-reader :as er]
            [hive-knowledge.graph.lifecycle-index :as li]
            [hive-knowledge.graph.navigate.shape :as shape]
            [hive-knowledge.graph.similarity]
            [hive-knowledge.graph.subgraph]))

(defn- edge [from to & {:keys [scope relation] :or {relation :relates}}]
  {:kg-edge/id (str from "->" to) :kg-edge/from from :kg-edge/to to
   :kg-edge/relation relation :kg-edge/scope scope :kg-edge/confidence 1.0})

(defrecord RecordingReader [edges calls]
  er/IEdgeReader
  (-scoped [_ scope]
    (swap! calls conj [:scoped scope])
    (filterv #(= scope (:kg-edge/scope %)) edges))
  (-limited [_ limit]
    (swap! calls conj [:limited limit])
    (into [] (take limit) edges))
  (-from [_ ids]
    (swap! calls conj [:from (set ids)])
    (group-by :kg-edge/from (filter #(contains? (set ids) (:kg-edge/from %)) edges)))
  (-to [_ ids]
    (swap! calls conj [:to (set ids)])
    (group-by :kg-edge/to (filter #(contains? (set ids) (:kg-edge/to %)) edges))))

(defn- recording [edges] (->RecordingReader edges (atom [])))

(defn- bounded-call? [[op arg]]
  (case op
    :scoped (some? arg)
    :limited (pos-int? arg)
    (:from :to) (and (set? arg) (seq arg))
    false))

(defn- assert-all-bounded [rdr]
  (is (seq @(:calls rdr)) "the store was asked something")
  (is (every? bounded-call? @(:calls rdr))
      (str "every read is scoped, limited or seeded: " @(:calls rdr))))

(def ^:private chain
  [(edge "a" "b" :scope "p1") (edge "b" "c" :scope "p1")
   (edge "c" "d" :scope "p2") (edge "d" "e" :scope "p2")])

;; -----------------------------------------------------------------------------
;; The facade
;; -----------------------------------------------------------------------------

(deftest unbounded-read-is-refused-test
  (binding [er/*edge-reader* (recording chain)]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unbounded"
                          (er/read-edges {})))
    (is (thrown? clojure.lang.ExceptionInfo (er/read-edges {:limit 0})))
    (is (empty? @(:calls er/*edge-reader*)) "a refused read never reaches the store")))

(deftest scope-routes-to-the-scope-index-test
  (let [rdr (recording chain)]
    (binding [er/*edge-reader* rdr]
      (is (= 2 (count (er/read-edges {:scope "p1"}))))
      (is (= 4 (count (er/read-edges {:scope #{"p1" "p2"}}))))
      (is (= 1 (count (er/read-edges {:scope "p2" :limit 1})))))
    (is (= #{[:scoped "p1"] [:scoped "p2"]} (set @(:calls rdr))))
    (is (not-any? #(= :limited (first %)) @(:calls rdr)))))

(deftest unscoped-read-is-capped-test
  (let [rdr (recording chain)]
    (binding [er/*edge-reader* rdr]
      (is (= 3 (count (er/scoped-or-capped nil 3))))
      (er/scoped-or-capped nil))
    (is (= [[:limited 3] [:limited er/default-unscoped-limit]] @(:calls rdr)))))

(deftest host-scoped-read-asks-the-host-for-the-bound-test
  (let [big   (mapv #(edge (str "n" %) (str "n" (inc %)) :scope "p") (range 100))
        asked (atom [])]
    (testing "a host with the bounded arity is asked for :limit and answers that many"
      (let [fetch (fn ([s] (swap! asked conj [:whole s]) big)
                    ([s {:keys [limit]}] (swap! asked conj [:limit s limit])
                     (into [] (take limit) big)))]
        (is (= 10 (count (er/host-scoped-read fetch "p" 10))))
        (is (= [[:limit "p" 10]] @asked) "the whole scope is never requested")))
    (testing "a host without it is read whole and cut to the bound"
      (let [old-host (fn [_] big)]
        (is (= 10 (count (er/host-scoped-read old-host "p" 10))))))
    (testing "an absent host answers empty"
      (is (= [] (er/host-scoped-read (constantly nil) "p" 10))))
    (is (pos-int? er/default-scoped-limit))))

(deftest neighborhood-is-bounded-hops-test
  (let [rdr (recording chain)]
    (binding [er/*edge-reader* rdr]
      (testing "two hops from a reach a-b, b-c, c-d only"
        (is (= #{"a->b" "b->c"} (set (map :kg-edge/id (er/neighborhood-edges ["a"] {:hops 2}))))))
      (testing "max-edges caps the result"
        (is (= 1 (count (er/neighborhood-edges ["b"] {:hops 3 :max-edges 1})))))
      (testing "a scope keeps and follows only its edges"
        (is (= #{"a->b" "b->c"}
               (set (map :kg-edge/id (er/neighborhood-edges ["a"] {:hops 5 :scope "p1"})))))))
    (assert-all-bounded rdr)
    (is (not-any? #(#{:limited :scoped} (first %)) @(:calls rdr))
        "seeded reads never fall back to a graph scan")))

;; -----------------------------------------------------------------------------
;; The per-request call sites
;; -----------------------------------------------------------------------------

(deftest subgraph-reads-seed-neighborhood-test
  (let [rdr (recording chain)]
    (binding [er/*edge-reader* rdr]
      (is (seq (#'hive-knowledge.graph.subgraph/fetch-kg-edges ["a"] nil)))
      (is (seq (#'hive-knowledge.graph.subgraph/fetch-kg-edges ["c"] "p2"))))
    (assert-all-bounded rdr)
    (is (every? #(#{:from :to} (first %)) @(:calls rdr)))))

(deftest enrich-reads-seed-neighborhood-test
  (let [rdr (recording chain)]
    (binding [er/*edge-reader* rdr]
      (is (seq (#'hive-knowledge.enrichment.envelope/fetch-kg-edges ["b"] nil)))
      (is (= [] (#'hive-knowledge.enrichment.envelope/fetch-kg-edges [] nil))
          "no seeds, no read"))
    (assert-all-bounded rdr)
    (is (every? #(#{:from :to} (first %)) @(:calls rdr)))))

(deftest digest-reads-are-scoped-or-capped-test
  (let [rdr (recording chain)]
    (binding [er/*edge-reader* rdr]
      (digest/cluster-themes {:scope "p1"})
      (digest/find-bridges {:scope #{"p1" "p2"}})
      (digest/cluster-themes {})
      (digest/snapshot-diff {:edges-a []}))
    (assert-all-bounded rdr)
    (is (= [[:scoped "p1"]] (take 1 @(:calls rdr))))))

(deftest orient-reads-are-scoped-or-capped-test
  (let [rdr (recording [])]
    (binding [er/*edge-reader* rdr]
      (shape/handle-orient {:scope "p1"})
      (shape/handle-orient {}))
    (assert-all-bounded rdr)
    (is (= [[:scoped "p1"] [:limited er/default-unscoped-limit]] @(:calls rdr)))))

(deftest similarity-reads-are-bounded-test
  (let [rdr (recording chain)]
    (binding [er/*edge-reader* rdr]
      (is (= #{"a" "b" "c"}
             (#'hive-knowledge.graph.similarity/neighborhood-node-ids "a")))
      (is (= #{"a" "b" "c" "d" "e"}
             (#'hive-knowledge.graph.similarity/collect-all-node-ids)))
      (is (= #{"a" "b" "c"}
             (#'hive-knowledge.graph.similarity/collect-node-ids-in-scope "p1"))))
    (assert-all-bounded rdr)))

(deftest decay-and-algo-reads-are-bounded-test
  (let [rdr (recording [])]
    (binding [er/*edge-reader* rdr
              li/*lifecycle-index* (li/db-lifecycle-index
                                    (constantly nil)
                                    {:update-confidence! (fn [& _] (throw (ex-info "write" {})))
                                     :remove-edge! (fn [& _] (throw (ex-info "write" {})))
                                     :edge-exists? (constantly false)
                                     :add-edge! (fn [& _] (throw (ex-info "write" {})))})]
      (testing "decay pages the last-verified index, never the edge reader"
        (is (= 0 (:evaluated (hooks/process-decay {}))))
        (hooks/process-decay {:scope "p1"})
        (is (empty? @(:calls rdr))))
      (p/-edges (adapters/make-default-reader {:strict? true}) {:scope "p2"}))
    (assert-all-bounded rdr)
    (is (some #{[:scoped "p2"]} @(:calls rdr)))))

;; -----------------------------------------------------------------------------
;; Source gate: the host's whole-graph reader has one caller
;; -----------------------------------------------------------------------------

(deftest only-the-edge-reader-touches-get-all-edges-test
  (let [allowed #{"edge_reader.clj" "kg.clj"}
        offenders (->> (file-seq (io/file "src"))
                       (filter #(re-find #"\.cljc?$" (.getName ^java.io.File %)))
                       (remove #(allowed (.getName ^java.io.File %)))
                       (filter #(str/includes? (slurp %) "get-all-edges"))
                       (mapv str))]
    (is (= [] offenders)
        "read edges through hive-knowledge.graph.edge-reader, never get-all-edges")))
