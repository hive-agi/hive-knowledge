(ns hive-knowledge.crystal.xpoll-access-test
  "Cross-project reads: the pure decision, the bounded recorder against a
   recording port, and the candidate scan against a stub query."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.crystal.xpoll-access :as xa])
  (:import [java.util.concurrent CountDownLatch TimeUnit ThreadPoolExecutor]))

(def ^:private read-from-other
  {:id "e1" :tags ["t"] :entry-project-id "hive-mcp"
   :accessing-project-id "hive-knowledge" :directory "/hk"})

;; =============================================================================
;; Pure decision
;; =============================================================================

(deftest a-cross-project-read-without-the-tag-is-recorded
  (is (= {:id "e1" :tag "xpoll:project:hive-knowledge"
          :accessing-project-id "hive-knowledge" :directory "/hk"}
         (xa/record-decision read-from-other))))

(deftest reads-that-record-nothing
  (testing "same project"
    (is (nil? (xa/record-decision (assoc read-from-other :accessing-project-id "hive-mcp")))))
  (testing "tag already present"
    (is (nil? (xa/record-decision
               (assoc read-from-other :tags ["t" "xpoll:project:hive-knowledge"])))))
  (testing "no real reader project"
    (doseq [p [nil "" "  " "global"]]
      (is (nil? (xa/record-decision (assoc read-from-other :accessing-project-id p))) (pr-str p))))
  (testing "no id"
    (is (nil? (xa/record-decision (dissoc read-from-other :id))))))

(deftest another-projects-tag-does-not-block-this-one
  (is (= "xpoll:project:hive-knowledge"
         (:tag (xa/record-decision
                (assoc read-from-other :tags ["xpoll:project:hive-agent"]))))))

;; =============================================================================
;; Recorder: off the read thread, bounded
;; =============================================================================

(deftest the-recorder-records-off-the-read-thread
  (let [recorded (atom [])
        done     (CountDownLatch. 1)
        caller   (Thread/currentThread)
        executor (xa/bounded-executor 4)
        handle   (xa/make-recorder {:record!  (fn [d]
                                               (swap! recorded conj [d (identical? caller (Thread/currentThread))])
                                               (.countDown done))
                                    :executor executor})]
    (try
      (is (= :queued (handle read-from-other)))
      (is (.await done 5 TimeUnit/SECONDS))
      (is (= [[(xa/record-decision read-from-other) false]] @recorded)
          "recorded once, never on the caller's thread")
      (is (nil? (handle (assoc read-from-other :accessing-project-id "hive-mcp")))
          "a same-project read queues nothing")
      (finally (.shutdownNow ^ThreadPoolExecutor executor)))))

(deftest the-recorder-drops-when-busy-and-never-queues-twice
  (let [gate     (CountDownLatch. 1)
        started  (CountDownLatch. 1)
        recorded (atom [])
        executor (xa/bounded-executor 1)
        handle   (xa/make-recorder {:record!  (fn [d]
                                               (.countDown started)
                                               (.await gate 5 TimeUnit/SECONDS)
                                               (swap! recorded conj (:id d)))
                                    :executor executor})
        read-of  (fn [id] (assoc read-from-other :id id))]
    (try
      (is (= :queued (handle (read-of "a"))) "taken by the worker")
      (is (.await started 5 TimeUnit/SECONDS))
      (is (= :pending (handle (read-of "a"))) "same recording in flight")
      (is (= :queued (handle (read-of "b"))) "fills the one queue slot")
      (is (= :dropped (handle (read-of "c"))) "queue full: dropped, not queued")
      (.countDown gate)
      (.shutdown ^ThreadPoolExecutor executor)
      (is (.awaitTermination ^ThreadPoolExecutor executor 5 TimeUnit/SECONDS))
      (is (= ["a" "b"] @recorded))
      (finally (.shutdownNow ^ThreadPoolExecutor executor)))))

(deftest a-failing-recording-frees-its-slot
  (let [calls    (atom 0)
        executor (xa/bounded-executor 2)
        handle   (xa/make-recorder {:record!  (fn [_] (swap! calls inc) (throw (ex-info "boom" {})))
                                    :executor executor})]
    (try
      (is (= :queued (handle read-from-other)))
      (.shutdown ^ThreadPoolExecutor executor)
      (is (.awaitTermination ^ThreadPoolExecutor executor 5 TimeUnit/SECONDS))
      (is (= 1 @calls))
      (finally (.shutdownNow ^ThreadPoolExecutor executor)))))

;; =============================================================================
;; Candidate scan
;; =============================================================================

(deftest candidate-queries-read-tagged-entries-then-newest
  (is (= [{:tags ["xpoll:project:hive"] :limit 50 :include-expired? false}
          {:limit 50 :include-expired? false :order-by [:updated :desc]}]
         (xa/candidate-queries "hive" 50)))
  (is (= [{:limit 50 :include-expired? false :order-by [:updated :desc]}]
         (xa/candidate-queries "global" 50))
      "no tag read for the root scope"))

(deftest scan-candidates-merges-distinct-and-bounded
  (let [asked (atom [])
        query (fn [opts]
                (swap! asked conj opts)
                (if (:tags opts)
                  [{:id "t1"} {:id "t2"}]
                  [{:id "t2"} {:id "n1"} {:id "n2"}]))]
    (is (= [{:id "t1"} {:id "t2"} {:id "n1"}] (xa/scan-candidates query "hive" 3)))
    (is (= 2 (count @asked)))))

(deftest a-failed-read-counts-as-no-entries
  (is (= [{:id "n1"}]
         (xa/scan-candidates (fn [opts]
                               (cond (:tags opts) {:error :milvus/read-incomplete}
                                     :else        [{:id "n1"}]))
                             "hive" 10)))
  (is (= [] (xa/scan-candidates (fn [_] (throw (ex-info "down" {}))) "hive" 10))))
