(ns hive-knowledge.memory.logic-search-pool-bound-test
  "MEM-LOGIC-SEARCH-POOL-BOUND: logic-search must not fan per-id store lookups
   onto the unbounded send-off pool, and must fail fast when the store's
   circuit is open.

   The stub store mimics milvus-clj: every PER-ID read (`mem-tags-of`,
   `mem-meta`) runs on a `clojure.core/future` that is slow (or never
   answers), derefed with a bounded timeout, exactly the shape that leaked a
   parked pool thread per id. The BATCH read is one call. No with-redefs, no
   Milvus: the effects are passed in as values."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.memory.kgmem :as kgmem]
            [hive-knowledge.memory.kgmem-batch :as kb]
            [hive-knowledge.memory.logic-search :as ls]))

;; =============================================================================
;; Fixture graph: hub <- n0..n(W-1), half tagged "fp"
;; =============================================================================

(def ^:private W 40)

(def ^:private ids (mapv #(str "n" %) (range W)))

(def ^:private facts
  {:tags  (into {"hub" #{"fp"}}
                (map-indexed (fn [i id] [id (if (even? i) #{"fp"} #{"arch"})]) ids))
   :meta  (into {"hub" {:type :decision :scope "p"}}
                (map (fn [id] [id {:type :decision :scope "p"}]) ids))
   :edges (mapv (fn [id] {:from id :to "hub" :relation :refines}) ids)})

(def ^:private graph (kgmem/->in-mem facts))

(defn- entries-for [want]
  (keep (fn [id]
          (when-let [m (get-in facts [:meta id])]
            {:id id :tags (vec (get-in facts [:tags id]))
             :type (:type m) :project-id (:scope m)}))
        want))

;; =============================================================================
;; Stub store
;; =============================================================================

(defn- per-id-read
  "milvus-clj shape: a future per call, bounded deref. Counts spawned futures."
  [{:keys [spawned per-id-ms]} f]
  (swap! spawned inc)
  (deref (future (Thread/sleep (long per-id-ms)) (f)) 50 nil))

(defrecord StubStore [graph cfg]
  kgmem/IKGMem
  (mem-tags-of [_ id] (or (per-id-read cfg #(kgmem/mem-tags-of graph id)) #{}))
  (mem-edges-from [_ id rel] (kgmem/mem-edges-from graph id rel))
  (mem-edges-to [_ id rel] (kgmem/mem-edges-to graph id rel))
  (mem-meta [_ id] (per-id-read cfg #(kgmem/mem-meta graph id)))
  (mem-window [_ s d] (kgmem/mem-window graph s d))
  (mem-window [_ s d o] (kgmem/mem-window graph s d o)))

(defrecord BatchStubStore [graph cfg]
  kgmem/IKGMem
  (mem-tags-of [_ id] (or (per-id-read cfg #(kgmem/mem-tags-of graph id)) #{}))
  (mem-edges-from [_ id rel] (kgmem/mem-edges-from graph id rel))
  (mem-edges-to [_ id rel] (kgmem/mem-edges-to graph id rel))
  (mem-meta [_ id] (per-id-read cfg #(kgmem/mem-meta graph id)))
  (mem-window [_ s d] (kgmem/mem-window graph s d))
  (mem-window [_ s d o] (kgmem/mem-window graph s d o))

  kb/IKGMemBatch
  (mem-prefetch [this want]
    (kb/hydrate this want
                {:circuit-open? (fn [] @(:circuit-open cfg))
                 :get-entries   (fn [batch]
                                  (swap! (:batch-calls cfg) inc)
                                  (when-let [ms (:batch-ms cfg)] (Thread/sleep (long ms)))
                                  (when (:unreachable? cfg)
                                    (throw (java.net.ConnectException. "stub: connection refused")))
                                  (entries-for batch))})))

(defn- cfg [& {:as over}]
  (merge {:spawned      (atom 0)
          :batch-calls  (atom 0)
          :circuit-open (atom false)
          :per-id-ms    0}
         over))

(def ^:private spec {:tags ["fp"] :type :decision})

(defn- run-search [store]
  (ls/search spec {:kgmem store :seed-ids ["hub"] :depth 1}))

(defn- live-send-off-threads []
  (count (filter #(.startsWith (.getName ^Thread %) "clojure-agent-send-off-pool")
                 (keys (Thread/getAllStackTraces)))))

;; =============================================================================
;; Tests
;; =============================================================================

(deftest legacy-per-id-path-fans-out-one-future-per-id
  (testing "baseline: a store without IKGMemBatch spawns >= W per-id futures"
    (let [c   (cfg)
          res (run-search (->StubStore graph c))]
      (is (contains? res :ok))
      (is (>= @(:spawned c) W)
          (str "per-id fan-out expected, spawned=" @(:spawned c))))))

(deftest batched-path-spawns-no-per-id-threads
  (let [c        (cfg :per-id-ms 2000)
        before   (live-send-off-threads)
        res      (run-search (->BatchStubStore graph c))
        after    (live-send-off-threads)
        expected (set (cons "hub" (keep-indexed (fn [i id] (when (even? i) id)) ids)))]
    (testing "one batched read for the whole window"
      (is (= 1 @(:batch-calls c))))
    (testing "zero per-id lookups -> zero pool threads for tag/meta goals"
      (is (zero? @(:spawned c)))
      (is (<= (- after before) 0)
          (str "send-off threads grew " before " -> " after)))
    (testing "same answers as the per-id path"
      (is (= expected (set (:ok res))))
      (is (= (set (:ok (run-search (->StubStore graph (cfg)))))
             (set (:ok res)))))))

(deftest circuit-open-fails-fast-without-touching-store
  (let [c  (cfg :batch-ms 5000 :per-id-ms 5000)
        _  (reset! (:circuit-open c) true)
        t0 (System/nanoTime)
        res (run-search (->BatchStubStore graph c))
        ms (/ (- (System/nanoTime) t0) 1e6)]
    (is (= :logic-search/store-unavailable (:error res)))
    (is (= :circuit-open (:cause res)))
    (is (zero? @(:batch-calls c)) "store must not be called while circuit open")
    (is (zero? @(:spawned c)))
    (is (< ms 1000) (str "fail-fast took " ms "ms"))))

(deftest unreachable-store-degrades-to-err
  (let [c   (cfg :unreachable? true :per-id-ms 5000)
        res (run-search (->BatchStubStore graph c))]
    (is (= :logic-search/store-unavailable (:error res)))
    (is (= :batch-read-failed (:cause res)))
    (is (= 1 @(:batch-calls c)))
    (is (zero? @(:spawned c)) "no per-id fallback fan-out after a failed batch")))

(deftest concurrent-searches-thread-growth-is-bounded
  (testing "16 concurrent searches against a slow store: per-id threads stay 0"
    ;; Plain Threads, not pmap: pmap itself rides the send-off pool and would
    ;; pollute the very count under test.
    (let [c       (cfg :per-id-ms 2000 :batch-ms 20)
          store   (->BatchStubStore graph c)
          before  (live-send-off-threads)
          results (atom [])
          threads (mapv (fn [_] (Thread. ^Runnable #(swap! results conj (run-search store))))
                        (range 16))
          _       (run! #(.start ^Thread %) threads)
          _       (run! #(.join ^Thread % 10000) threads)
          after   (live-send-off-threads)]
      (is (= 16 (count @results)))
      (is (every? #(contains? % :ok) @results))
      (is (= 16 @(:batch-calls c)))
      (is (zero? @(:spawned c)))
      (is (<= (- after before) 0)
          (str "send-off threads grew " before " -> " after)))))

(deftest view-semantics
  (let [view (kb/->view graph ["a" "b"] [{:id "a" :tags ["x"] :type :note :project-id "p"}])]
    (is (= #{"x"} (kgmem/mem-tags-of view "a")))
    (is (= {:type :note :scope "p" :created nil} (kgmem/mem-meta view "a")))
    (testing "asked but missing -> unknown, like a per-id miss"
      (is (= #{} (kgmem/mem-tags-of view "b")))
      (is (nil? (kgmem/mem-meta view "b")))))
  (testing "non-batch store passes through prefetch unchanged"
    (is (= {:ok graph} (kb/prefetch graph ["a"])))))
