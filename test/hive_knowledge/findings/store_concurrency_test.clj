;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.findings.store-concurrency-test
  "One defect, one entry, one card, and no lost sighting: concurrent reports,
   a sighting inside the card-open window, a stale store, refused card
   links, a failing sink, memo eviction and memo age."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-knowledge.findings.core :as fc]
            [hive-knowledge.findings.store :as fs]
            [hive-knowledge.findings.store-test :as st]
            [hive-spi.memory.ports :as ports])
  (:import [java.util.concurrent CyclicBarrier TimeUnit TimeoutException]))

(use-fixtures :each (fn [t] (#'fs/reset-memo!) (t) (#'fs/reset-memo!)))

(def finding st/finding)

(defn- tags-of [store] (mapv str (:tags (first (vals @(:entries store))))))

;; A store wrapper: reads pass through READ-HOOK first; writes may be refused.
(defrecord HookStore [inner read-hook refuse-update?]
  ports/IMemoryStore
  (add-entry! [_ e] (ports/add-entry! inner e))
  (get-entry [_ id] (read-hook) (ports/get-entry inner id))
  (update-entry! [_ id u] (if (refuse-update? u) {:success? false :error :refused} (ports/update-entry! inner id u)))
  (query-entries [_ q] (read-hook) (ports/query-entries inner q)))

(defn- hook-store [inner read-hook] (->HookStore inner read-hook (constantly false)))

(defn- barrier-hook
  "The first two reads wait on a 2-party barrier (1 s timeout, so a lock that
   makes the second thread wait cannot hang the test)."
  []
  (let [b (CyclicBarrier. 2) n (atom 0)]
    (fn [] (when (<= (swap! n inc) 2)
             (try (.await b 1 TimeUnit/SECONDS)
                  (catch TimeoutException _ nil)
                  (catch java.util.concurrent.BrokenBarrierException _ nil))))))

(deftest t1-two-concurrent-first-reports-are-one-entry-one-card
  (let [inner (st/stub-store) store (hook-store inner (barrier-hook)) sink (st/stub-sink)
        fs* [(future (fs/record! store sink finding))
             (future (fs/record! store sink (assoc finding :finding/run "run-2")))]
        rs (mapv #(deref % 10000 :timeout) fs*)]
    (is (= 1 (count @(:entries inner))) "one entry")
    (is (= 1 (count @(:cards sink))) "one card")
    (is (= #{:opened :sighted} (set (map :status rs))))
    (is (= "finding-count:2" (some #(re-find #"finding-count:\d+" %) (tags-of inner))))))

(deftest t2-eight-concurrent-sightings-are-all-kept
  (let [inner (st/stub-store) sink (st/stub-sink)
        _ (fs/record! inner sink finding)
        runs (mapv #(str "run-s" %) (range 8))
        fs* (mapv (fn [r] (future (fs/record! inner sink (assoc finding :finding/run r)))) runs)
        _ (run! #(deref % 10000 :timeout) fs*)
        tags (tags-of inner)]
    (is (some #{"finding-count:9"} tags))
    (is (every? (set tags) (map #(str "run:" %) runs)))))

(defrecord ReentrantSink [inner store]
  fs/ICardSink
  (open-card! [_ req]
    (fs/record! @store inner (assoc finding :finding/run "run-2"))
    (fs/open-card! inner req))
  (append-line! [_ id line] (fs/append-line! inner id line)))

(deftest t3-a-sighting-during-the-card-open-is-not-erased
  (let [store (st/stub-store) inner (st/stub-sink)
        sink (->ReentrantSink inner (atom store))
        r (fs/record! store sink finding)
        tags (tags-of store)]
    (is (= :opened (:status r)))
    (is (some #{"run:run-2"} tags))
    (is (some #{"finding-count:2"} tags))
    (is (some #{(str "finding-card:" (:card-id r))} tags))
    (is (= 1 (count @(:cards inner))))))

(defn- stale-store
  "Reads hide every entry written less than 500 ms ago."
  [inner written-at]
  (reify ports/IMemoryStore
    (add-entry! [_ e] (let [r (ports/add-entry! inner e)] (swap! written-at assoc (:id e) (System/currentTimeMillis)) r))
    (get-entry [_ id] (when (< 500 (- (System/currentTimeMillis) (get @written-at id 0))) (ports/get-entry inner id)))
    (update-entry! [_ id u] (swap! written-at assoc id (System/currentTimeMillis)) (ports/update-entry! inner id u))
    (query-entries [_ q] (filterv #(< 500 (- (System/currentTimeMillis) (get @written-at (:id %) 0)))
                                  (ports/query-entries inner q)))))

(deftest t4-a-stale-store-still-gives-one-entry-one-card
  (let [inner (st/stub-store) store (stale-store inner (atom {})) sink (st/stub-sink)
        a (fs/record! store sink finding)
        _ (Thread/sleep 10)
        b (fs/record! store sink (assoc finding :finding/run "run-2"))]
    (is (= [:opened :sighted] [(:status a) (:status b)]))
    (is (= 1 (count @(:entries inner))))
    (is (= 1 (count @(:cards sink))))
    (is (= 2 (:count b)))
    (is (some #{"finding-count:2"} (tags-of inner)))))

(deftest t5-a-refused-card-link-is-reported-and-no-second-card
  (let [inner (st/stub-store)
        refused (atom 0)
        ;; the FIRST write that carries a card tag (the card link) is refused
        store (->HookStore inner (fn [])
                           #(and (some (fn [t] (.startsWith (str t) "finding-card:")) (:tags %))
                                 (= 1 (swap! refused inc))))
        sink (st/stub-sink)
        a (fs/record! store sink finding)
        b (fs/record! store sink (assoc finding :finding/run "run-2"))]
    (is (= :opened (:status a)))
    (is (= :findings/card-link-failed (get-in a [:card-error :error])))
    (is (= "card-1" (:card-id a)))
    (is (= 1 (count @(:cards sink))) "the next sighting opens no second card")
    (is (= "card-1" (:card-id b)))))

(defrecord FlakySink [inner fails]
  fs/ICardSink
  (open-card! [_ req] (if (pos? (swap! fails dec)) (throw (ex-info "sink down" {})) (fs/open-card! inner req)))
  (append-line! [_ id line] (fs/append-line! inner id line)))

(deftest t6-a-failed-card-is-opened-by-the-next-sighting-once
  (let [store (st/stub-store) inner (st/stub-sink) sink (->FlakySink inner (atom 2))
        a (fs/record! store sink finding)
        b (fs/record! store sink (assoc finding :finding/run "run-2"))
        c (fs/record! store sink (assoc finding :finding/run "run-3"))]
    (is (= :findings/card-open-failed (get-in a [:card-error :error])))
    (is (= "card-1" (:card-id b)))
    (is (= "card-1" (:card-id c)))
    (is (= 1 (count @(:cards inner))))
    (is (some #{"finding-card:card-1"} (tags-of store)))
    (is (some #{"finding-count:3"} (tags-of store)))))

(deftest t7-memo-eviction-falls-back-to-the-store
  (let [store (st/stub-store) sink (st/stub-sink)
        mk #(assoc finding :finding/subject (str "s/op-" %))
        n (inc fs/memo-max)
        clock (atom 0)
        opts {:now-fn #(swap! clock inc)}]
    ;; the first finding is older than the retention bound when the memo
    ;; overflows; every other one is young and must be kept
    (fs/record! store sink (mk 0) opts)
    (reset! clock (inc fs/memo-retain-ms))
    (doseq [i (range 1 n)] (fs/record! store sink (mk i) opts))
    (is (<= (count @@#'fs/memo) fs/memo-max))
    (is (not (contains? @@#'fs/memo (fc/fingerprint (mk 0)))) "the oldest was evicted")
    (let [r (fs/record! store sink (assoc (mk 0) :finding/run "run-2") opts)]
      (is (= :sighted (:status r)))
      (is (= 2 (:count r)))
      (is (= n (count @(:entries store))))
      (is (= n (count @(:cards sink)))))))

(deftest t8-an-old-memo-entry-is-not-used
  (let [store (st/stub-store) sink (st/stub-sink)
        clock (atom 1000)
        opts {:now-fn #(deref clock)}
        a (fs/record! store sink finding opts)
        id (:finding-id a)]
    ;; someone else (a human, another process) changed the entry in the store
    (swap! (:entries store) update-in [id :tags] conj "run:outside")
    (testing "a fresh memo wins over the store"
      (fs/record! store sink (assoc finding :finding/run "run-2") opts)
      (is (not (some #{"run:outside"} (tags-of store)))))
    (swap! (:entries store) update-in [id :tags] conj "run:outside")
    (reset! clock (+ 1000 fs/memo-ttl-ms 1))
    (testing "past the TTL the store is read"
      (fs/record! store sink (assoc finding :finding/run "run-3") opts)
      (is (some #{"run:outside"} (tags-of store)))
      (is (some #{"run:run-3"} (tags-of store))))))

;; -----------------------------------------------------------------------------
;; Round 2: no lock across the sink, bounded waits, the opening mark, memo
;; retention, a throwing link write, the run-tag cap.
;; -----------------------------------------------------------------------------

(defn- mk [i] (assoc finding :finding/subject (str "s/op-" i)))

(defn- stripe-of [f] (mod (hash (fc/fingerprint f)) 64))

(defn- pair-where
  "Two findings (mk i), (mk j), i < j, whose stripes satisfy (PRED si sj)."
  [pred]
  (first (for [i (range 200) j (range (inc i) 200)
               :when (pred (stripe-of (mk i)) (stripe-of (mk j)))]
           [(mk i) (mk j)])))

(defn- latch [] (java.util.concurrent.CountDownLatch. 1))

(defn- await! [^java.util.concurrent.CountDownLatch l ms]
  (.await l (long ms) TimeUnit/MILLISECONDS))

(defn- cards-for [sink f]
  (count (filter #(some #{(str "finding-fp:" (fc/fingerprint f))} (:tags (:request %)))
                 (vals @(:cards sink)))))

(defn- stored-tags [store f]
  (mapv str (:tags (get @(:entries store) (fc/entry-id (fc/fingerprint f))))))

(defrecord FnSink [inner open-fn]
  fs/ICardSink
  (open-card! [_ req] (open-fn req) (fs/open-card! inner req))
  (append-line! [_ id line] (fs/append-line! inner id line)))

(defn- req-fp [req] (fc/tag-value (:tags req) :fp))

(defn- blocking-sink
  "A sink whose open-card! of F's card counts ENTERED down, then waits on
   RELEASE (at most 5 s) before it opens the card, the first time only."
  [inner f entered release]
  (let [first? (atom true)]
    (->FnSink inner (fn [req]
                      (when (and (= (fc/fingerprint f) (req-fp req))
                                 (compare-and-set! first? true false))
                        (.countDown ^java.util.concurrent.CountDownLatch entered)
                        (await! release 5000))))))

(deftest t-inv-sinks-that-report-each-other-do-not-deadlock
  ;; reviewer's trace 1: fa and fb in different stripes; each sink's
  ;; open-card! reports the other finding from another thread
  (let [[fa fb] (pair-where not=)
        store (st/stub-store) inner (st/stub-sink)
        b (CyclicBarrier. 2) reported (atom #{}) sink-ref (atom nil)
        other {(fc/fingerprint fa) fb (fc/fingerprint fb) fa}
        open-fn (fn [req]
                  (let [fp (req-fp req) o (other fp)]
                    (when (and o (not (contains? @reported fp)))
                      (swap! reported conj fp)
                      (try (.await b 1 TimeUnit/SECONDS) (catch Exception _ nil))
                      (deref (future (fs/record! store @sink-ref (assoc o :finding/run "run-x")))
                             6000 :timeout))))
        sink (->FnSink inner open-fn)
        _ (reset! sink-ref sink)
        rs [(future (fs/record! store sink fa)) (future (fs/record! store sink fb))]
        out (mapv #(deref % 4000 :timeout) rs)]
    (is (not-any? #{:timeout} out) "both record! calls return within 4 s")
    (is (= 2 (count @(:entries store))))
    (is (= 2 (count @(:cards inner))))))

(deftest t-hung-a-blocked-sink-does-not-block-its-stripe
  (let [[f1 f2] (pair-where =)
        store (st/stub-store) inner (st/stub-sink)
        entered (latch) release (latch)
        sink (blocking-sink inner f1 entered release)
        first-call (future (fs/record! store sink f1))]
    (try
      (is (await! entered 2000) "the first sink call is blocked")
      (let [t0 (System/nanoTime)
            r2 (deref (future (fs/record! store sink f2)) 1000 :timeout)]
        (is (= :opened (:status r2)) "the same stripe records within 1 s")
        (is (< (- (System/nanoTime) t0) 1000000000)))
      (finally (.countDown release)))
    (let [r1 (deref first-call 3000 :timeout)]
      (is (= :opened (:status r1)))
      (is (some? (:card-id r1)))
      (is (nil? (:card-error r1)))
      (is (some #{(str "finding-card:" (:card-id r1))} (stored-tags store f1)) "linked"))))

(deftest t-mark-a-sighting-while-the-card-opens-opens-none
  (let [store (st/stub-store) inner (st/stub-sink)
        entered (latch) release (latch)
        sink (blocking-sink inner finding entered release)
        first-call (future (fs/record! store sink finding))]
    (try
      (is (await! entered 2000))
      (let [r (deref (future (fs/record! store sink (assoc finding :finding/run "run-2"))) 2000 :timeout)]
        (is (= :sighted (:status r)))
        (is (true? (:card-opening? r)))
        (is (= 0 (count @(:cards inner))) "no card opened by the sighting"))
      (finally (.countDown release)))
    (let [r1 (deref first-call 3000 :timeout)
          tags (stored-tags store finding)]
      (is (= :opened (:status r1)))
      (is (= 1 (count @(:cards inner))))
      (is (some #{"finding-count:2"} tags))
      (is (some #{(str "finding-card:" (:card-id r1))} tags)))))

(deftest t-evict-a-young-entry-survives-memo-pressure-under-staleness
  ;; reviewer's B6 trace with the stale store (hides writes younger than 500 ms)
  (let [inner (st/stub-store) store (stale-store inner (atom {})) sink (st/stub-sink)
        fp0 (mk "fp0")
        a (fs/record! store sink fp0)
        b (fs/record! store sink (assoc fp0 :finding/run "run-2"))]
    (dotimes [i 2100] (fs/record! store sink (mk i)))
    (let [c (fs/record! store sink (assoc fp0 :finding/run "run-3"))
          tags (stored-tags inner fp0)]
      (is (= [:opened :sighted] [(:status a) (:status b)]))
      (is (= :sighted (:status c)))
      (is (= 3 (:count c)))
      (is (= 1 (cards-for sink fp0)) "one card for fp0")
      (is (some #{"finding-count:3"} tags))
      (is (some #{(str "finding-card:" (:card-id a))} tags)))))

(defrecord ThrowOnceStore [inner thrown?]
  ports/IMemoryStore
  (add-entry! [_ e] (ports/add-entry! inner e))
  (get-entry [_ id] (ports/get-entry inner id))
  (update-entry! [_ id u]
    (if (and (some #(.startsWith (str %) "finding-card:") (:tags u))
             (compare-and-set! thrown? false true))
      (throw (ex-info "io" {}))
      (ports/update-entry! inner id u)))
  (query-entries [_ q] (ports/query-entries inner q)))

(deftest t-link-throw-a-throwing-link-write-opens-no-second-card
  (let [inner (st/stub-store) store (->ThrowOnceStore inner (atom false)) sink (st/stub-sink)
        a (fs/record! store sink finding)
        b (fs/record! store sink (assoc finding :finding/run "run-2"))]
    (is (= :opened (:status a)))
    (is (= :findings/card-link-failed (get-in a [:card-error :error])))
    (is (= "card-1" (:card-id a)))
    (is (= :sighted (:status b)))
    (is (= "card-1" (:card-id b)) "the remembered card")
    (is (= 1 (count @(:cards sink))) "1 card in all")))

(deftest t-takeover-a-stale-mark-is-taken-over
  ;; review round 3, B9: the late opener neither links nor remembers its card
  ;; and names it in its answer
  (let [store (st/stub-store) inner (st/stub-sink)
        entered (latch) release (latch)
        sink (blocking-sink inner finding entered release)]
    (binding [fs/*card-open-bound-ms* 50]
      (let [first-call (future (fs/record! store sink finding))
            r (try
                (is (await! entered 2000))
                (Thread/sleep 120)
                (deref (future (fs/record! store sink (assoc finding :finding/run "run-2"))) 2000 :timeout)
                (finally (.countDown release)))
            a (deref first-call 3000 :timeout)
            taker (:card-id r)]
        (is (= :sighted (:status r)))
        (is (not (:card-opening? r)))
        (is (some? taker) "the stale mark was taken over and a card opened")
        (is (= 2 (count @(:cards inner))) "2 cards exist")
        (is (= [(str "finding-card:" taker)]
               (filterv #(.startsWith ^String % "finding-card:") (stored-tags store finding)))
            "the stored tags hold exactly one finding-card tag, the taker's")
        (is (= :opened (:status a)))
        (is (not= taker (:card-id a)))
        (is (= {:error :findings/card-open-superseded :card-id (:card-id a) :current taker}
               (:card-error a))
            "A's answer names its late card and the current one")
        (let [later (fs/record! store sink (assoc finding :finding/run "run-3"))]
          (is (= taker (:card-id later)) "a later sighting answers the taker's card"))))))

(defrecord BlockingAddStore [inner entered release]
  ports/IMemoryStore
  (add-entry! [_ e]
    (.countDown ^java.util.concurrent.CountDownLatch entered)
    (await! release 5000)
    (ports/add-entry! inner e))
  (get-entry [_ id] (ports/get-entry inner id))
  (update-entry! [_ id u] (ports/update-entry! inner id u))
  (query-entries [_ q] (ports/query-entries inner q)))

(deftest t-busy-a-held-lock-answers-busy-within-the-bound
  (let [inner (st/stub-store) entered (latch) release (latch)
        store (->BlockingAddStore inner entered release) sink (st/stub-sink)
        holder (future (fs/record! store sink finding))]
    (try
      (is (await! entered 2000) "the holder is blocked inside add-entry!")
      (binding [fs/*lock-wait-ms* 200]
        (let [t0 (System/nanoTime)
              r (deref (future (fs/record! store sink (assoc finding :finding/run "run-2"))) 2000 :timeout)]
          (is (= {:status :busy :fingerprint (fc/fingerprint finding)} r))
          (is (< (- (System/nanoTime) t0) 1000000000) "within the bound")
          (is (= [] @(:writes inner)) "no write while the holder blocks")))
      (finally (.countDown release)))
    (is (= :opened (:status (deref holder 3000 :timeout))))
    (is (= [:add :update] @(:writes inner)) "only the holder's add and card link")))

(defrecord ErrorOnceSink [inner thrown?]
  fs/ICardSink
  (open-card! [_ req]
    (if (compare-and-set! thrown? false true)
      (throw (AssertionError. "sink assert"))
      (fs/open-card! inner req)))
  (append-line! [_ id line] (fs/append-line! inner id line)))

(deftest t-sink-error-an-error-clears-the-mark-and-the-next-sighting-retries
  (let [store (st/stub-store) inner (st/stub-sink) sink (->ErrorOnceSink inner (atom false))
        a (fs/record! store sink finding)]
    (is (= :opened (:status a)))
    (is (= :findings/card-open-failed (get-in a [:card-error :error])))
    (is (nil? (:opening (get @@#'fs/memo (fc/fingerprint finding)))) "mark cleared")
    (let [b (fs/record! store sink (assoc finding :finding/run "run-2"))]
      (is (= "card-1" (:card-id b)))
      (is (some #{"finding-card:card-1"} (stored-tags store finding)))
      (is (= 1 (count @(:cards inner)))))))

(deftest t-runs-run-tags-are-capped-the-count-is-exact
  (let [store (st/stub-store) sink (st/stub-sink)]
    (fs/record! store sink finding)
    (dotimes [i 40] (fs/record! store sink (assoc finding :finding/run (str "run-s" i))))
    (let [tags (stored-tags store finding)
          runs (fc/tag-values tags :run)]
      (is (= 32 (count runs)))
      (is (= (mapv #(str "run-s" %) (range 8 40)) runs) "the newest are kept")
      (is (some #{"finding-count:41"} tags)))))

(deftest t-burst-twenty-thousand-new-fingerprints-are-not-quadratic
  ;; review round 3, N1: eviction runs at most once per second and costs one
  ;; pass. The loop stops at 20 s so a quadratic memo fails, not hangs.
  (let [store (st/stub-store) sink (st/stub-sink)
        clock (atom 0)
        opts {:now-fn #(deref clock)}
        n 20000
        t0 (System/nanoTime)
        deadline (+ t0 20000000000)
        statuses (loop [i 0 acc (transient [])]
                   (if (or (= i n) (> (System/nanoTime) deadline))
                     (persistent! acc)
                     (recur (inc i) (conj! acc (:status (fs/record! store sink (mk (str "b" i)) opts))))))
        ms (quot (- (System/nanoTime) t0) 1000000)]
    (println "burst of" (count statuses) "reports took" ms "ms")
    (is (= n (count statuses)) "all 20000 reports finished within 20 s")
    (is (every? #{:opened} statuses))
    (is (> (count @@#'fs/memo) fs/memo-max) "young entries are kept, the map grows")
    (reset! clock (+ fs/memo-ttl-ms 2000))
    (fs/record! store sink (mk "after-ttl") opts)
    (is (<= (count @@#'fs/memo) fs/memo-max) "one report past the TTL shrinks the map")))

(deftest t-unlinked-a-remembered-card-not-yet-linked-is-never-evicted
  ;; review round 3, B10: the link write throws once; the card id then lives
  ;; only in the memo, which must keep it past the retention bound
  (let [inner (st/stub-store) store (->ThrowOnceStore inner (atom false)) sink (st/stub-sink)
        clock (atom 0)
        opts {:now-fn #(deref clock)}
        fp0 (mk "fp0")
        a (fs/record! store sink fp0 opts)]
    (is (= :findings/card-link-failed (get-in a [:card-error :error])))
    (is (= "card-1" (:card-id a)))
    (reset! clock (+ fs/memo-retain-ms 1000))
    (dotimes [i 2100] (fs/record! store sink (mk i) opts))
    (let [b (fs/record! store sink (assoc fp0 :finding/run "run-2") opts)]
      (is (= :sighted (:status b)))
      (is (= "card-1" (:card-id b)) "the answer names card-1")
      (is (some #{"finding-card:card-1"} (stored-tags inner fp0)) "the card tag is now stored")
      (is (= 1 (cards-for sink fp0)) "1 card for that fingerprint"))))

;; -----------------------------------------------------------------------------
;; Round 4: the memo's hard ceiling, a backwards clock, an orphaned card.
;; -----------------------------------------------------------------------------

(deftest t-ceiling-a-store-that-refuses-every-link-cannot-leak-the-memo
  ;; Review round 4, N9: point 7 of the amendment keeps an unlinked card
  ;; entry for ever, and while the store refuses EVERY link write nothing
  ;; heals. 5000 openings left 5000 entries at ten times the TTL. The hard
  ;; ceiling now drops the oldest anyway and logs.
  ;; the bounds are shrunk so the test is quick; `cap-memo` reads them per
  ;; pass, so with-redefs is the same code path as production
  (with-redefs [fs/memo-max 10 fs/memo-hard-max 30]
    (let [inner (st/stub-store)
          store (->HookStore inner (fn [])
                             #(boolean (some (fn [t] (.startsWith (str t) "finding-card:")) (:tags %))))
          sink (st/stub-sink)
          clock (atom 0)
          opts {:now-fn #(deref clock)}
          n (+ fs/memo-hard-max 5)]
      ;; every write of a card tag is refused, so nothing ever links and no
      ;; entry ever becomes evictable the ordinary way
      (dotimes [i n]
        (swap! clock + fs/memo-evict-interval-ms)   ; every report a fresh second
        (let [r (fs/record! store sink (mk i) opts)]
          (is (= :opened (:status r)) (str "report " i))
          (is (contains? #{:findings/card-link-failed :findings/card-open-failed}
                         (get-in r [:card-error :error]))
              (str "report " i " is loud: " (pr-str (:card-error r))))))
      (let [m @@#'fs/memo]
        ;; the ceiling is HARD, not a target: a report past it drops the map
        ;; back to the ordinary bound, so the memo can never leak
        (is (<= (count m) fs/memo-hard-max)
            (str "the memo is held at its ceiling, was " (count m)))
        (testing "the entries that survive are the newest"
          (is (contains? m (fc/fingerprint (mk (dec n)))))
          (is (not (contains? m (fc/fingerprint (mk 0)))))))
      (testing "a dropped entry is met again, and its forgotten card is loud"
        (swap! clock + fs/memo-evict-interval-ms)
        (let [r (fs/record! store sink (mk 0) opts)
              err (get-in r [:card-error :error])]
          ;; the entry is still in the STORE, so this is a sighting; only the
          ;; memo forgot its card, so a second card is opened and its link
          ;; refused -- never silent
          (is (= :sighted (:status r)))
          (is (contains? #{:findings/card-open-failed :findings/card-link-failed} err)
              (pr-str (:card-error r)))))
      (testing "the ceiling sits well above the leak bound, so an ordinary burst is untouched"
        (is (> fs/memo-hard-max (* 2 fs/memo-max)))))))

(deftest t-clock-a-backwards-clock-does-not-disable-eviction
  ;; Review round 4, N13: the gate compared :evicted-at with a raw difference,
  ;; so after a clock that stepped back the difference stayed negative and
  ;; `(< diff interval)` kept answering true -- eviction off for ever, until
  ;; the clock climbed back past the old stamp.
  (let [store (st/stub-store) sink (st/stub-sink)
        clock (atom 0)
        opts {:now-fn #(deref clock)}
        n (+ fs/memo-max 2)]
    (doseq [i (range n)] (fs/record! store sink (mk i) opts))
    ;; a pass already ran at clock 0 (over the size) and kept everything,
    ;; because none is older than the retention bound
    (is (> (count @@#'fs/memo) fs/memo-max))
    (is (= 0 (:evicted-at (meta @@#'fs/memo))))
    ;; a second later they are old enough to go
    (reset! clock (+ fs/memo-retain-ms 1000))
    (fs/record! store sink (mk "late") opts)
    (is (= fs/memo-max (count @@#'fs/memo)) "the ordinary pass trimmed to memo-max")
    (is (= (+ fs/memo-retain-ms 1000) (:evicted-at (meta @@#'fs/memo))))
    ;; NOW the clock goes BACKWARDS, below every entry: with the old gate no
    ;; pass would ever run again and the map would only grow. A pass must run
    ;; (the stamp follows the clock back), and nothing is old enough to trim
    ;; against the backstepped clock, so the map grows by the one report.
    (reset! clock 1000)
    (fs/record! store sink (mk "after-backstep") opts)
    (is (= 1000 (:evicted-at (meta @@#'fs/memo)))
        "a pass ran despite the backstep: the stamp followed the clock back")
    (is (= (inc fs/memo-max) (count @@#'fs/memo)) "nothing was old enough to trim yet")
    (testing "once the backstepped clock is past the retention bound the entries go"
      (reset! clock (+ 1000 fs/memo-retain-ms 1000))
      (fs/record! store sink (mk "settled") opts)
      (is (= fs/memo-max (count @@#'fs/memo))))
    (testing "and the gate throttles again: 999 ms later no pass runs"
      (swap! clock + 999)
      (let [before (count @@#'fs/memo)]
        (fs/record! store sink (mk "throttled") opts)
        (is (= (inc before) (count @@#'fs/memo)) "the map grew, no pass ran")))))

(deftest t-orphan-a-superseded-opener-adopts-its-card-when-the-taker-failed
  ;; Review round 4, N12: B times the mark out (so it supersedes A) and B's
  ;; own sink then fails, remembering no card. A's card was left with nobody
  ;; owning it. A now adopts it: it links, it is remembered, and the next
  ;; sighting answers it -- still exactly the cards that were really opened.
  (let [inner (st/stub-store) sink (st/stub-sink)
        entered (latch) release (latch)
        first? (atom true)
        bsink (->FnSink sink
                        (fn [req]
                          (when (and (= (fc/fingerprint finding) (req-fp req))
                                     (compare-and-set! first? true false))
                            (.countDown ^java.util.concurrent.CountDownLatch entered)
                            (await! release 5000))))
        b-sink (reify fs/ICardSink
                 (open-card! [_ req]
                   (if (= (fc/fingerprint finding) (req-fp req))
                     {:err {:error :kanban/provider-unavailable}}
                     (fs/open-card! sink req)))
                 (append-line! [_ id line] (fs/append-line! sink id line)))]
    (binding [fs/*card-open-bound-ms* 40]
      (let [a (future (fs/record! inner bsink finding))
            r (try
                (is (await! entered 2000))
                (Thread/sleep 100)
                ;; B: same finding, its sink fails, so it supersedes with :current nil
                (fs/record! inner b-sink (assoc finding :finding/run "run-2"))
                (finally (.countDown release)))
            ra (deref a 3000 :timeout)
            the-card (:card-id ra)]
        (is (= :kanban/provider-unavailable (get-in r [:card-error :error])))
        (is (= :opened (:status ra)))
        (is (some? the-card))
        (is (= {:error :findings/card-open-superseded :card-id the-card
                :current nil :adopted? true}
               (:card-error ra))
            "A names its card as superseded, says it adopted it, and no current card exists")
        (is (nil? (:card-error (fs/record! inner sink (assoc finding :finding/run "run-3"))))
            "nil card-error: a later sighting links nothing new")
        (is (= [(str "finding-card:" the-card)]
               (filterv #(.startsWith ^String % "finding-card:") (stored-tags inner finding)))
            "exactly one finding-card tag, A's adopted card")
        (let [later (fs/record! inner sink (assoc finding :finding/run "run-4"))]
          (is (= the-card (:card-id later)) "and the card is A's, remembered")
          (is (= 1 (count @(:cards sink))) "one card for the finding"))))))

(deftest t-interrupt-an-interrupted-link-wait-keeps-the-flag
  ;; review round 3, N6: the reporter waits in tryLock in the link phase
  ;; (another thread holds the stripe) and is interrupted there
  (let [store (st/stub-store) inner (st/stub-sink)
        ^java.util.concurrent.locks.ReentrantLock l (#'fs/stripe (fc/fingerprint finding))
        held (latch) release (latch) reporter (atom nil)
        holder-start (fn []
                       (future
                         (.lock l)
                         (try (.countDown held) (await! release 5000)
                              (finally (.unlock l)))))
        holder (atom nil)
        sink (->FnSink inner (fn [_]
                               (reset! reporter (Thread/currentThread))
                               (reset! holder (holder-start))
                               (await! held 2000)))
        call (future (binding [fs/*lock-wait-ms* 5000]
                       (let [r (fs/record! store sink finding)]
                         [r (Thread/interrupted)])))]
    (try
      (is (await! held 2000) "the stripe is held by another thread")
      (Thread/sleep 100)
      (some-> ^Thread @reporter .interrupt)
      (let [[r flag] (deref call 3000 [:timeout false])]
        (is (= :findings/card-link-failed (get-in r [:card-error :error])))
        (is (= "card-1" (:card-id r)))
        (is (true? flag) "the interrupt flag is restored"))
      (finally
        (.countDown release)
        (some-> @holder (deref 3000 :timeout))))))

(deftest t-dateless-a-mark-on-an-evicted-fingerprint-cannot-wedge-eviction
  ;; Review round 4, F1 (NO-SHIP blocker): `mark-opening!` was a bare
  ;; `assoc-in`, so a fingerprint evicted during the card-open window was
  ;; re-created as {fp {:opening {..}}} with NO :at. The next `cap-memo` pass
  ;; read `(- now (:at v))` on it -- `(- now nil)` -- and threw a
  ;; NullPointerException INSIDE `remember!`'s swap!, which aborts that
  ;; record! and, because the poison entry stays, every later one: eviction
  ;; wedged for the rest of the process. Both halves are covered here: the
  ;; guard that makes a dateless entry harmless, and the writer that no longer
  ;; creates one.
  (with-redefs [fs/memo-max 6 fs/memo-hard-max 10 fs/memo-evict-interval-ms 1]
    (let [inner (st/stub-store) sink (st/stub-sink)
          clock (atom 1000)
          opts {:now-fn (fn [] (swap! clock inc))}]
      (testing "a dateless entry is aged, whatever shape arrives"
        (let [fp (fc/fingerprint (mk "poison"))]
          (is (= :opened (:status (fs/record! inner sink (mk "poison") opts))))
          ;; the exact poison shape a racing eviction leaves behind
          (swap! @#'fs/memo assoc fp {:opening {:token "tok" :at (deref clock)}})
          (is (not (contains? (get @@#'fs/memo fp) :at)) "the entry has no :at")
          (is (= :opened (:status (fs/record! inner sink (mk "after-poison") opts)))
              "a report over the ceiling runs a pass and does not throw")
          (testing "and the empty-map and bare-nil shapes are no worse"
            (swap! @#'fs/memo assoc "no-at-map" {})
            (swap! @#'fs/memo assoc "bare-nil" nil)
            ;; push the map over the ceiling so a pass walks all three shapes
            (doseq [i (range 12)]
              (is (= :opened (:status (fs/record! inner sink (mk (str "fill-" i)) opts))))))))
      (testing "concurrent churn past the hard ceiling never answers an NPE"
        ;; a store that refuses every card-tag write: no entry ever becomes
        ;; evictable the ordinary way, so every pass must lean on the hard
        ;; ceiling -- the stage that sorts by age
        (let [refusing (->HookStore inner (fn [])
                                    #(boolean (some (fn [t] (.startsWith (str t) "finding-card:"))
                                                    (:tags %))))
              errors (atom []) results (atom [])
              workers (mapv (fn [i]
                              (future
                                (dotimes [j 3]
                                  (try
                                    (swap! results conj (:status (fs/record! refusing sink (mk (str "c" i "-" j)) opts)))
                                    (catch Throwable t (swap! errors conj t))))))
                            (range 24))]
          (run! #(deref % 15000 :timeout) workers)
          (is (= [] (mapv #(str (class %)) (filter #(instance? NullPointerException %) @errors)))
              "no NullPointerException from any of the 72 reports")
          (is (= [] @errors) (pr-str (mapv #(str (class %)) @errors)))
          (is (= 72 (count @results)) "every report answered")
          (is (every? #{:opened :sighted} @results) (pr-str (frequencies @results)))
          (is (<= (count @@#'fs/memo) fs/memo-hard-max)
              (str "the ceiling still holds, was " (count @@#'fs/memo)))
          (testing "and the memo still accepts plain reports afterwards"
            (is (= :opened (:status (fs/record! refusing sink (mk "after-churn") opts))))
            (is (contains? @@#'fs/memo (fc/fingerprint (mk "after-churn"))))))))))
