;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.memory.logic-search-bench
  "Bench for the W3 logic-search stage acceptance:
     hydrate + run* under 100ms for window ≤200 facts.

   Bench scope decided in `20260429150754-3686de50`:
     - Synthetic InMemKGMem fixture (≤200 facts in window).
     - hive-weave.parallel/bounded-pmap for the 5-query sweep —
       concurrency 4, per-item timeout 5000ms, fallback nil.
     - 3 sweep iterations × 5 queries = 15 samples.
     - Median + max reported per query; max < 100ms is the gate.

   Run via the hot-REPL recipe (`20260429134742-13f1247a`):
     (load-file \"/abs/path/logic_search_bench.clj\")
     (in-ns 'hive-knowledge.memory.logic-search-bench)
     (run-bench)"
  (:require [hive-knowledge.memory.kgmem :as kgmem]
            [hive-knowledge.memory.logic-search :as ls]
            [hive-weave.parallel :as wp]
            [clojure.string]
            [clojure.set]))

;; =============================================================================
;; Fixture — deterministic 250-id graph, depth=1 window ≤200
;; =============================================================================

(def tag-pool
  ["stratified-design" "architecture" "cppb" "fp" "slap" "abstraction"
   "refactoring" "onion" "ddd" "actions-calculations-data" "railway"
   "result-monad" "bounded-context" "aggregate" "isp" "dip" "solid"
   "single-responsibility" "kg-edge" "memory-search" "logic-programming"])

(def ^:private rng (java.util.Random. 42))
(defn- rint [n] (.nextInt rng n))

(defn- gen-id [i] (format "fact-%04d" i))

(defn- gen-tags-for [_]
  (let [n (+ 2 (rint 3))]
    (set (take n (shuffle tag-pool)))))

(defn- gen-edges [n-ids n-edges]
  (into []
        (map (fn [_]
               (let [from (gen-id (rint n-ids))
                     to   (gen-id (rint n-ids))
                     rel  (rand-nth [:refines :derived-from :depends-on :implements])]
                 {:from from :to to :relation rel})))
        (range n-edges)))

(defn build-fixture
  "250 ids, ~750 edges (avg out-degree 3). depth=1 window from 10 seeds
   stays under 200 ids in expectation."
  []
  (let [ids   (mapv gen-id (range 250))
        tags  (into {} (map (fn [id] [id (gen-tags-for id)])) ids)
        edges (gen-edges 250 750)
        types [:axiom :principle :decision :convention :note]
        meta  (into {} (map (fn [id]
                              [id {:type    (rand-nth types)
                                   :scope   (rand-nth [:global :hive-mcp :hive-knowledge])
                                   :created (+ 1700000000 (rint 1000000))}]))
                    ids)]
    {:tags tags :edges edges :meta meta}))

(def fixture-store (kgmem/->in-mem (build-fixture)))

;; =============================================================================
;; Bench
;; =============================================================================

(def queries
  ["stratified-design"
   "CPPB collect promote pipeline boundary"
   "DDD bounded context aggregate"
   "Railway-oriented programming Result"
   "SOLID ISP DIP single responsibility"])

(defn- pick-seeds
  "Pick 10 seed ids whose tags overlap the query's tokens — mirrors the
   shape of vanilla seeds the stage receives in production."
  [{:keys [tags] :as _facts} q n]
  (let [q-toks (set (re-seq #"[a-zA-Z0-9-]+" (clojure.string/lower-case q)))
        scored (->> tags
                    (map (fn [[id ts]]
                           [id (count (clojure.set/intersection q-toks ts))]))
                    (filter (fn [[_ s]] (pos? s)))
                    (sort-by (fn [[_ s]] (- s)))
                    (mapv first))]
    (vec (take n (concat scored (keys tags))))))

(def seeds-by-q
  (let [facts (build-fixture)]
    (into {}
          (map (fn [q] [q (pick-seeds facts q 10)]))
          queries)))

(defn- bench-query [q]
  (let [seeds (seeds-by-q q)
        spec  (ls/spec-from-query q)
        t0    (System/nanoTime)
        out   (binding [kgmem/*kgmem* fixture-store]
                (ls/search spec {:seed-ids seeds :depth 1 :limit 50}))
        t1    (System/nanoTime)
        ms    (/ (- t1 t0) 1e6)]
    {:q q
     :ms (double (/ (Math/round (* ms 100.0)) 100.0))
     :ok? (and (map? out) (contains? out :ok))
     :hits (when (and (map? out) (contains? out :ok)) (count (:ok out)))
     :window (count (kgmem/mem-window fixture-store seeds 1))}))

(defn run-sweep
  "One parallel sweep — bounded-pmap across queries with concurrency 4
   and per-item 5s timeout. Returns vector of per-query maps."
  []
  (vec (wp/bounded-pmap {:concurrency 4 :timeout-ms 5000 :fallback nil}
                        bench-query
                        queries)))

(defn run-bench
  "Run 3 sweeps, group samples per query, return summary + verdict."
  []
  (let [sweeps (vec (repeatedly 3 run-sweep))
        by-q   (group-by :q (mapcat identity sweeps))
        per-q  (mapv (fn [q]
                       (let [samples (mapv :ms (by-q q))
                             sorted  (sort samples)
                             median  (nth sorted (quot (count sorted) 2))
                             max-ms  (apply max samples)
                             window  (:window (first (by-q q)))
                             hits    (:hits (first (by-q q)))]
                         {:q       q
                          :samples samples
                          :median  median
                          :max     max-ms
                          :window  window
                          :hits    hits
                          :under-100ms? (< max-ms 100.0)}))
                     queries)]
    {:per-q per-q
     :all-under-100ms? (every? :under-100ms? per-q)
     :all-windows-≤200? (every? #(<= (:window %) 200) per-q)
     :summary {:max-window  (apply max (map :window per-q))
               :worst-max-ms (apply max (map :max per-q))
               :median-of-medians (let [ms (sort (map :median per-q))]
                                    (nth ms (quot (count ms) 2)))}}))
