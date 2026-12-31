(ns hive-working-memory.datalevin-store-test
  "What the conformance suite does not pin: the CAS under sustained contention
   (16 writers x 250 updates, 0 lost), restart resume (a delta from a cursor
   taken before close is delivered after reopen), and the config seam."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-spi.working-memory.conformance :as conf]
            [hive-spi.working-memory.lifecycle :as lifecycle]
            [hive-spi.working-memory.ports :as ports]
            [hive-working-memory.config :as config]
            [hive-working-memory.datalevin-store :as dl]
            [hive-working-memory.test-support :as ts]
            [datalevin.core :as d]))

(use-fixtures :each ts/with-temp-root)

(defn- counter-of [e] (parse-long (:claim e)))

(defn- increment-until-done!
  "Do N successful read-increment-CAS writes on [w k], retrying on conflict.
   Answers {:ok n :conflicts c}."
  [s w k n]
  (loop [ok 0 conflicts 0]
    (if (= ok n)
      {:ok ok :conflicts conflicts}
      (let [cur (ports/get-entry s w k)
            r (ports/put-cas! s (conf/sample-entry w k (str (inc (counter-of cur)))
                                                   {:status :working})
                              (:revision cur))]
        (cond
          (:ok? r) (recur (inc ok) conflicts)
          (= :wm/revision-conflict (:error r)) (recur ok (inc conflicts))
          :else (throw (ex-info "unexpected refusal" {:result r})))))))

(deftest cas-race-16-writers-x-250-loses-no-update
  (let [s (ts/make-store)
        writers 16
        per-writer 250
        base (:entry (ports/put-cas! s (conf/sample-entry "w" "counter" "0" {:status :working}) nil))
        start (java.util.concurrent.CountDownLatch. 1)
        fs (doall (for [_ (range writers)]
                    (future (.await start) (increment-until-done! s "w" "counter" per-writer))))
        _ (.countDown start)
        results (mapv deref fs)
        successes (reduce + (map :ok results))
        conflicts (reduce + (map :conflicts results))
        final (ports/get-entry s "w" "counter")
        lost (- successes (- (:revision final) (:revision base)))]
    (println (format "CAS-RACE writers=%d per-writer=%d successes=%d conflicts=%d final-rev=%d counter=%d lost=%d"
                     writers per-writer successes conflicts (:revision final)
                     (counter-of final) lost))
    (is (= (* writers per-writer) successes))
    (is (= 0 lost) "every accepted write advanced the revision exactly once")
    (is (= (* writers per-writer) (counter-of final))
        "every increment is in the value: none overwrote another")
    (is (= (:id base) (:id final)) "the key kept its minted id through 4000 writes")))

(deftest in-transaction-cas-refuses-a-stale-current
  ;; The stripe lock serialises the writers of one store, so the race above
  ;; never reaches the database CAS. This drives the write path past the
  ;; judge with a CURRENT that is already stale, which is what a writer that
  ;; read before another writer committed holds: only the `:db.fn/cas` datom
  ;; in the transaction can refuse it.
  (let [s (ts/make-store)
        land! (fn [_ k stored current] (@#'dl/land! (:core s) k stored current))
        k (dl/dk "w" "k")
        r1 (:entry (ports/put-cas! s (conf/sample-entry "w" "k" "one" {:status :working}) nil))
        r2 (:entry (ports/put-cas! s (assoc r1 :claim "two") (:revision r1)))]
    (testing "an update stamped over a stale current"
      (let [r (land! s k (assoc r1 :claim "lost" :revision (inc (:revision r1))) r1)]
        (is (= :wm/revision-conflict (:error r)) (pr-str r))
        (is (= r2 (:current r)) "the refusal carries what the key holds now")
        (is (= r2 (ports/get-entry s "w" "k")) "the stale write did not land")))
    (testing "a create over a key another writer already created"
      (let [r (land! s k (assoc r1 :claim "second creator" :revision 1) nil)]
        (is (= :wm/revision-conflict (:error r)) (pr-str r))
        (is (= r2 (ports/get-entry s "w" "k")))))))

(deftest two-opens-of-one-directory-share-one-store
  (let [path (ts/temp-dir!)
        ;; a second spelling of the same directory
        other (str path "/../" (.getName (java.io.File. ^String path)))
        a (ts/open-at! path)
        b (ts/open-at! other)
        seen (promise)
        _ (ports/watch! a "w" "k" (fn [e] (deliver seen (:claim e))))]
    (is (= (dl/path a) (dl/path b)) "both spellings name one real path")
    (is (identical? (:core a) (:core b)) "one core: one connection, stripes and watchers")
    (testing "a watch armed through one handle sees a write through the other"
      (is (:ok? (ports/put-cas! b (conf/sample-entry "w" "k" "through b") nil)))
      (is (= "through b" (deref seen 2000 :timeout))))
    (testing "close order: the first close leaves the other handle working"
      (config/close-store! a)
      (is (= :wm/store-unavailable
             (:error (try (ports/get-entry a "w" "k") nil
                          (catch clojure.lang.ExceptionInfo e (ex-data e)))))
          "a closed handle refuses")
      (is (= "through b" (:claim (ports/get-entry b "w" "k"))))
      (let [k (ports/get-entry b "w" "k")]
        (is (:ok? (ports/put-cas! b (assoc k :claim "after a closed") (:revision k)))))
      (config/close-store! a)
      (is (= "after a closed" (:claim (ports/get-entry b "w" "k")))
          "a second close of a handle releases nothing more"))
    (testing "the last close closes the directory; a later open starts afresh"
      (config/close-store! b)
      (let [c (ts/open-at! path)]
        (is (not (identical? (:core b) (:core c))))
        (is (= "after a closed" (:claim (ports/get-entry c "w" "k"))))))
    (testing "a directory open with other opts is refused"
      (is (= :opts-mismatch
             (:reason (try (config/open-store {:backend :datalevin :path path
                                               :opts {:validate-data? true}})
                           nil
                           (catch clojure.lang.ExceptionInfo e (ex-data e)))))))))

(defn- open-refusal
  "The ex-data of the refusal opening PATH answers, or :opened."
  [path]
  (try (ts/open-at! path) :opened
       (catch clojure.lang.ExceptionInfo e (ex-data e))))

(deftest a-foreign-directory-is-refused-and-left-untouched
  (testing "a datalevin database made without the marker"
    (let [path (ts/temp-dir!)
          conn (d/get-conn path {:kg/name {:db/valueType :db.type/string}} {})]
      (d/transact! conn [{:kg/name "someone else's"}])
      (d/close conn)
      (let [r (open-refusal path)]
        (is (= :wm/store-unavailable (:error r)) (pr-str r))
        (is (= :foreign-directory (:reason r))))
      (let [conn (d/get-conn path nil {})]
        (try
          (is (not-any? #(= "wm" (namespace %)) (keys (d/schema conn)))
              "no :wm/* attribute was installed in it")
          (is (= 1 (count (d/datoms (d/db conn) :eav))) "and no datom was written")
          (finally (d/close conn))))))
  (testing "an empty datalevin database (schema only) of another tool"
    (let [path (ts/temp-dir!)]
      (d/close (d/get-conn path {:kg/name {:db/valueType :db.type/string}} {}))
      (is (= :foreign-directory (:reason (open-refusal path))))))
  (testing "a directory of other files"
    (let [path (ts/temp-dir!)]
      (spit (str path "/notes.txt") "not a database")
      (is (= :foreign-directory (:reason (open-refusal path))))))
  (testing "a store this module made reopens; an empty directory is claimed"
    (let [path (ts/temp-dir!)
          s (ts/open-at! path)]
      (ports/put-cas! s (conf/sample-entry "w" "k" "x") nil)
      (config/close-store! s)
      (is (= "x" (:claim (ports/get-entry (ts/open-at! path) "w" "k")))))))

(deftest a-bounded-delta-parses-about-a-page-not-the-workspace
  (let [s (ts/make-store)
        n 500
        cap 3400
        filler (apply str (repeat 400 "x"))
        _ (doseq [i (range n)]
            (ports/put-cas! s (conf/sample-entry "w" (format "k%04d" i) (str i " " filler)) nil))
        parsed (atom 0)
        read-entry @#'dl/read-entry
        pages (with-redefs [dl/read-entry (fn [blob] (swap! parsed inc) (read-entry blob))]
                (loop [cursor nil pages []]
                  (reset! parsed 0)
                  (let [d (ports/delta-since s "w" cursor {:max-chars cap})
                        page {:delivered (count (:entries d)) :parsed @parsed
                              :keys (map :key (:entries d))}
                        pages (conj pages page)]
                    (if (:truncated? d)
                      (recur (:cursor d) pages)
                      pages))))
        delivered (mapcat :keys pages)]
    (println (format "DELTA-DRAIN entries=%d cap=%d pages=%d parsed=%d max-parsed-per-page=%d"
                     n cap (count pages) (reduce + (map :parsed pages))
                     (apply max (map :parsed pages))))
    (is (= (map #(format "k%04d" %) (range n)) delivered)
        "the drain delivers every key once, in key order")
    (is (every? #(<= (:parsed %) (inc (:delivered %))) pages)
        "a page parses what it delivers plus at most the one that did not fit")
    (is (<= (reduce + (map :parsed pages)) (+ n (count pages)))
        "the whole drain parses each blob about once, not once per page")))

(deftest a-caller-print-binding-cannot-corrupt-the-blob
  (let [path (ts/temp-dir!)
        s (ts/open-at! path)
        e (conf/sample-entry "w" "k" "claim" {:provenance {:run-id "r1"}})
        stored (binding [*print-length* 2
                         *print-level* 1
                         *print-namespace-maps* true]
                 (:entry (ports/put-cas! s e nil)))]
    (is (some? stored))
    (is (= stored (ports/get-entry s "w" "k")) "the blob read back is the entry stored")
    (is (= [stored] (:entries (ports/delta-since* s "w" nil))))
    (config/close-store! s)
    (is (= stored (ports/get-entry (ts/open-at! path) "w" "k")) "and it survives a reopen"))
  (testing "a blob that does not read back is refused before it is written"
    (let [s (ts/make-store)
          read-entry @#'dl/read-entry]
      (with-redefs [dl/read-entry (fn [blob] (some-> (read-entry blob) (assoc :claim "drifted")))]
        (is (= :wm/invalid-entry
               (:error (try (ports/put-cas! s (conf/sample-entry "w" "k" "x") nil) nil
                            (catch clojure.lang.ExceptionInfo ex (ex-data ex)))))))
      (is (nil? (ports/get-entry s "w" "k"))))))

(deftest a-nul-in-workspace-or-key-is-refused
  (let [s (ts/make-store)
        refusal (fn [f] (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))]
    (is (= {:error :wm/invalid-entry :reason :nul-in-id}
           (refusal #(ports/put-cas! s (conf/sample-entry "w\u0000a" "b" "x") nil))))
    (is (= :nul-in-id
           (:reason (refusal #(ports/put-cas! s (conf/sample-entry "w" "a\u0000b" "x") nil)))))
    (is (= :nul-in-id (:reason (refusal #(ports/get-entry s "w" "a\u0000b")))))
    (is (= :nul-in-id (:reason (refusal #(ports/watch! s "w\u0000" "k" identity)))))
    (is (empty? (:entries (ports/delta-since* s "w" nil))) "nothing was written")))

(deftest datalevin-failures-are-classified-by-ex-data
  (let [cas-failed? @#'dl/cas-failed?
        unique-failed? @#'dl/unique-failed?
        path (ts/temp-dir!)
        conn (d/get-conn path {:t/u {:db/valueType :db.type/string :db/unique :db.unique/value}
                               :t/n {:db/valueType :db.type/long}} {})
        thrown (fn [tx] (try (d/transact! conn tx) nil (catch Exception e e)))]
    (try
      (d/transact! conn [{:t/u "one" :t/n 1}])
      (let [eid (d/q '[:find ?e . :where [?e :t/u "one"]] (d/db conn))
            cas-ex (thrown [[:db.fn/cas eid :t/n 7 8]])
            unique-ex (thrown [{:t/u "one"}])]
        (testing "datalevin's own exceptions carry ex-data"
          (is (= :transact/cas (:error (ex-data cas-ex))))
          (is (= :transact/unique (:error (ex-data unique-ex))))
          (is (cas-failed? cas-ex))
          (is (not (unique-failed? cas-ex)))
          (is (unique-failed? unique-ex))
          (is (not (cas-failed? unique-ex)))))
      (finally (d/close conn))))
  (testing "a message that merely contains the letters is not a cas failure"
    (is (not (@#'dl/cas-failed? (ex-info "ClassCastException because of a case" {}))))
    (is (not (@#'dl/cas-failed? (Exception. "cannot cast; because"))))
    (is (not (@#'dl/unique-failed? (ex-info "unique constraint" {:error :io/other})))
        "ex-data, when present, decides")))

(deftest restart-resume-delivers-the-delta-from-a-pre-close-cursor
  (let [path (ts/temp-dir!)
        s1 (ts/open-at! path)
        a1 (:entry (ports/put-cas! s1 (conf/sample-entry "w" "a" "a-one" {:status :working}) nil))
        _ (ports/put-cas! s1 (conf/sample-entry "w" "b" "b-one") nil)
        cursor (:cursor (ports/delta-since* s1 "w" nil))
        ;; after the cursor: an edit of a, a new key c, a settle of b
        a2 (:entry (ports/put-cas! s1 (assoc a1 :claim "a-two") (:revision a1)))
        _ (ports/put-cas! s1 (conf/sample-entry "w" "c" "c-one") nil)
        b (ports/get-entry s1 "w" "b")
        b2 (:entry (ports/put-cas! s1 (lifecycle/settle b) (:revision b)))
        _ (config/close-store! s1)
        s2 (ts/open-at! path)
        d (ports/delta-since* s2 "w" cursor)
        by-key (into {} (map (juxt :key identity)) (:entries d))]
    (println (format "RESTART delivered=%s" (pr-str (sort (keys by-key)))))
    (is (= #{"a" "b" "c"} (set (keys by-key))) "every key written after the cursor re-delivers")
    (is (= "a-two" (:claim (by-key "a"))))
    (is (= (:revision a2) (:revision (by-key "a"))))
    (is (= :settled (:status (by-key "b"))))
    (is (= b2 (by-key "b")) "the entry survives the restart byte for byte")
    (is (empty? (:entries (ports/delta-since* s2 "w" (:cursor d))))
        "and the answered cursor is caught up")
    (testing "after reopen the store still enforces its rules"
      (is (= :wm/terminal (:error (ports/put-cas! s2 (assoc b2 :claim "x") (:revision b2)))))
      (is (= :wm/revision-conflict
             (:error (ports/put-cas! s2 (conf/sample-entry "w" "c" "again") nil))))
      (let [r (ports/put-cas! s2 (conf/sample-entry "w" "d" "d-one") nil)]
        (is (:ok? r))
        (is (not (contains? (set (map :id (vals by-key))) (:id (:entry r))))
            "ids minted after reopen are fresh")))))

(deftest watch-delivers-async-on-its-own-thread
  (let [s (ts/make-store)
        seen (promise)
        cancel (ports/watch! s "w" "k" (fn [_] (deliver seen (.getName (Thread/currentThread)))))]
    (try
      (ports/put-cas! s (conf/sample-entry "w" "k" "x") nil)
      (is (= "hive-working-memory-watch" (deref seen 2000 :timeout)))
      (finally (cancel) (cancel)))))

(deftest a-throwing-watcher-never-fails-the-write
  (let [s (ts/make-store)
        later (promise)
        c1 (ports/watch! s "w" "k" (fn [_] (throw (ex-info "boom" {}))))
        c2 (ports/watch! s "w" "k" (fn [e] (deliver later (:claim e))))]
    (try
      (is (:ok? (ports/put-cas! s (conf/sample-entry "w" "k" "x") nil)))
      (is (= "x" (deref later 2000 :timeout)))
      (finally (c1) (c2)))))

(deftest a-watcher-cancelled-before-delivery-is-not-called
  ;; One watch thread per store: hold it on a first delivery, queue a
  ;; delivery for a second key, cancel that key's watcher, then release.
  (let [s (ts/make-store)
        holding (promise)
        release (promise)
        called (atom [])
        c1 (ports/watch! s "w" "blocker" (fn [_] (deliver holding true) @release))
        c2 (ports/watch! s "w" "k" (fn [e] (swap! called conj (:claim e))))]
    (try
      (ports/put-cas! s (conf/sample-entry "w" "blocker" "b") nil)
      (is (true? (deref holding 2000 :timeout)) "the watch thread is held")
      (ports/put-cas! s (conf/sample-entry "w" "k" "queued before the cancel") nil)
      (c2)
      (deliver release true)
      ;; a later delivery on the same thread proves the queued one has run
      (let [after (promise)
            c3 (ports/watch! s "w" "k" (fn [e] (deliver after (:claim e))))
            cur (ports/get-entry s "w" "k")]
        (ports/put-cas! s (assoc cur :claim "after") (:revision cur))
        (is (= "after" (deref after 2000 :timeout)))
        (c3))
      (is (= [] @called) "the cancelled watcher was never called")
      (finally (deliver release true) (c1) (c2)))))

(deftest supersession-across-reopen-resolves
  (let [path (ts/temp-dir!)
        s1 (ts/open-at! path)
        r1 (:entry (ports/put-cas! s1 (conf/sample-entry "w" "old" "o" {:status :working}) nil))
        settled (:entry (ports/put-cas! s1 (lifecycle/settle r1) (:revision r1)))
        _ (config/close-store! s1)
        s2 (ts/open-at! path)
        r (ports/put-cas! s2 (conf/sample-entry "w" "new" "n" {:supersedes (:id settled)}) nil)]
    (is (:ok? r))
    (is (= (:id settled) (:supersedes (:entry r))))
    (testing "a supersession may not cross workspaces"
      (is (= :wm/not-found
             (:error (ports/put-cas! s2 (conf/sample-entry "w2" "new" "n" {:supersedes (:id settled)}) nil)))))))

(deftest config-open-store-refuses-bad-config
  (doseq [[cfg reason] [[nil :not-a-map]
                        [{:backend :nats :path "/tmp/x"} :unknown-backend]
                        [{:backend :datalevin} :no-path]
                        [{:backend :datalevin :path " "} :no-path]]]
    (let [data (try (config/open-store cfg) nil
                    (catch clojure.lang.ExceptionInfo e (ex-data e)))]
      (is (= :wm/store-unavailable (:error data)) (pr-str cfg))
      (is (= reason (:reason data)) (pr-str cfg)))))

(deftest config-open-store-answers-a-port-store
  (let [s (ts/open-at! (ts/temp-dir!))]
    (is (dl/store? s))
    (is (satisfies? ports/IWorkingMemoryStore s))
    (config/close-store! s)
    (config/close-store! s)
    (config/close-store! nil)))
