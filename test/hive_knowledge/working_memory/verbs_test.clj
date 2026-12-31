(ns hive-knowledge.working-memory.verbs-test
  "Every verb and every refusal of `memory workspace`, against the hive-spi
   reference store copied under test."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.working-memory.verbs :as v]
            [hive-spi.working-memory.ports :as ports]
            [hive-spi.working-memory.reference-store :as ref]))

(def ws "20261206145338-62fa303d")
(def plan-ws "20261206143613-0dd38bc2")

(defn ctx
  ([] (ctx {}))
  ([over]
   (let [cursors (atom {}) writes (atom []) released (atom [])
         consolidated (atom [])]
     (merge {:store (ref/make-store)
             :consolidator (reify ports/IConsolidation
                             (consolidate! [_ e]
                               (swap! consolidated conj e)
                               {:ok? true :long-term-id "20261206000000-0000abcd"
                                :edges [{:relation :derived-from :to (:workspace-id e)}]}))
             :activator (reify ports/IActivation
                          (activate [_ w opts] {:workspace-id w :entries [] :cursor {} :opts opts}))
             :resolve-workspace {ws {:kind :card :title "card"} plan-ws {:kind :plan :title "plan"}}
             :caller {:agent "ling-a"}
             :cursor-of (fn [c w] (get @cursors [c w]))
             :set-cursor! (fn [c w cur] (swap! cursors assoc [c w] cur))
             :note-write! (fn [c e] (swap! writes conj [c (:key e)]))
             :release! (fn [c w] (swap! released conj [c w]))
             ;; consolidation runs after the answer; here, at once
             :submit! (fn [f] (f))
             ::cursors cursors ::writes writes ::released released
             ::consolidated consolidated}
            over))))

(deftest workspace-id-rule
  (let [c (ctx)]
    (testing "missing"
      (is (= :wm/missing-param (:error (v/put c {:key "k" :claim "x"})))))
    (testing "free slug refused"
      (is (= :wm/invalid-workspace (:error (v/put c {:workspace "my-epic" :key "k" :claim "x"})))))
    (testing "well formed but unknown"
      (is (= :wm/unknown-workspace (:error (v/put c {:workspace "20990101000000-deadbeef" :key "k" :claim "x"})))))
    (testing "card and plan ids resolve"
      (is (:ok? (v/put c {:workspace ws :key "k" :claim "x"})))
      (is (:ok? (v/put c {:workspace plan-ws :key "k" :claim "x"}))))
    (testing "no resolver wired"
      (is (= :wm/store-unavailable
             (:error (v/put (ctx {:resolve-workspace nil}) {:workspace ws :key "k" :claim "x"})))))))

(deftest out-of-scope-workspace-is-refused
  (let [seen (atom [])
        c (ctx {:visible? (fn [info] (swap! seen conj info) (not= "plan" (:title info)))})]
    (is (:ok? (v/put c {:workspace ws :key "k" :claim "x"})))
    (doseq [r [(v/put c {:workspace plan-ws :key "k" :claim "x"})
               (v/get-entry c {:workspace plan-ws})
               (v/delta c {:workspace plan-ws})
               (v/activate c {:workspace plan-ws})
               (v/settle c {:workspace plan-ws :key "k" :expected_revision 1})
               (v/abandon c {:workspace plan-ws :key "k" :expected_revision 1 :reason "r"})]]
      (is (= :wm/out-of-scope (:error r))))
    (is (empty? (:entries (ports/delta-since (:store c) plan-ws nil nil))) "nothing was written")
    (is (= {:kind :plan :title "plan"} (last @seen)) "the gate sees the resolved workspace")))

(deftest put-creates-updates-and-conflicts
  (let [c (ctx)
        r1 (v/put c {:workspace ws :key "plan" :claim "step 1" :sha "abc" :run "run-1"})]
    (is (:ok? r1))
    (is (= :working (get-in r1 [:entry :status])))
    (is (= {:agent "ling-a"} (get-in r1 [:entry :owner])))
    (is (= {:run-id "run-1"} (get-in r1 [:entry :provenance])))
    (is (= [["ling-a" "plan"]] @(::writes c)) "a write is noted for the block")
    (testing "create over an existing key conflicts and answers :current"
      (let [r (v/put c {:workspace ws :key "plan" :claim "again"})]
        (is (= :wm/revision-conflict (:error r)))
        (is (= "step 1" (get-in r [:current :claim])))))
    (testing "update with the revision read; string revision accepted"
      (let [r (v/put c {:workspace ws :key "plan" :claim "step 2"
                        :expected_revision (str (get-in r1 [:entry :revision]))})]
        (is (:ok? r))
        (is (= (get-in r1 [:entry :id]) (get-in r [:entry :id])))))
    (testing "stale revision conflicts"
      (is (= :wm/revision-conflict
             (:error (v/put c {:workspace ws :key "plan" :claim "x" :expected_revision 1})))))))

(deftest put-refusals
  (let [c (ctx)]
    (is (= :wm/missing-param (:error (v/put c {:workspace ws :claim "x"}))))
    (is (= :wm/missing-param (:error (v/put c {:workspace ws :key "k"}))))
    (is (= :wm/missing-param (:error (v/put c {:workspace ws :key "k" :claim "  "}))))
    (is (= :wm/invalid-param (:error (v/put c {:workspace ws :key (apply str (repeat 129 "k")) :claim "x"}))))
    (is (= :wm/invalid-param (:error (v/put c {:workspace ws :key "k" :claim (apply str (repeat 16385 "x"))}))))
    (is (= :wm/invalid-param (:error (v/put c {:workspace ws :key "k" :claim "x" :status "settled"}))))
    (is (= :wm/invalid-param (:error (v/put c {:workspace ws :key "k" :claim "x" :expected_revision "two"}))))
    (is (= :wm/invalid-param (:error (v/put c {:workspace ws :key "k" :claim "x" :expected_revision -1}))))
    (testing "sha and branch are bounded"
      (is (= :wm/invalid-param (:error (v/put c {:workspace ws :key "k" :claim "x" :sha (apply str (repeat 65 "a"))}))))
      (is (= :wm/invalid-param (:error (v/put c {:workspace ws :key "k" :claim "x" :branch (apply str (repeat 257 "b"))}))))
      (is (:ok? (v/put c {:workspace ws :key "k64" :claim "x" :sha (apply str (repeat 64 "a"))
                          :branch (apply str (repeat 256 "b"))}))))
    (testing "supersedes of an id nobody minted"
      (is (= :wm/not-found (:error (v/put c {:workspace ws :key "k" :claim "x"
                                             :supersedes "20200101000000-00000000"})))))
    (testing "a store that throws answers data"
      (let [boom (reify ports/IWorkingMemoryStore
                   (get-entry [_ _ _] (throw (RuntimeException. "down")))
                   (put-cas! [_ _ _] (throw (RuntimeException. "down")))
                   (watch! [_ _ _ _] (fn []))
                   (delta-since [_ _ _ _] (throw (RuntimeException. "down"))))]
        (is (= :wm/store-unavailable (:error (v/put (ctx {:store boom}) {:workspace ws :key "k" :claim "x"}))))
        (is (= :wm/store-unavailable (:error (v/get-entry (ctx {:store boom}) {:workspace ws}))))
        (is (= :wm/store-unavailable (:error (v/delta (ctx {:store boom}) {:workspace ws}))))))))

(deftest get-one-and-list
  (let [c (ctx)]
    (v/put c {:workspace ws :key "a" :claim "A"})
    (v/put c {:workspace ws :key "b" :claim "B"})
    (is (= "A" (get-in (v/get-entry c {:workspace ws :key "a"}) [:entry :claim])))
    (is (nil? (:entry (v/get-entry c {:workspace ws :key "zz"}))))
    (let [r (v/get-entry c {:workspace ws})]
      (is (= 2 (:count r)))
      (is (false? (:more? r))))
    (is (= :wm/invalid-param (:error (v/get-entry c {:workspace ws :max_chars 0}))))
    (is (empty? @(::cursors c)) "get leaves the cursor alone")))

(deftest delta-server-cursor-and-given-cursor
  (let [c (ctx)]
    (v/put c {:workspace ws :key "a" :claim "A"})
    (let [d1 (v/delta c {:workspace ws})]
      (is (= 1 (:count d1)))
      (is (= :server (:cursor-source d1)))
      (is (= {"a" 1} (get @(::cursors c) ["ling-a" ws]))))
    (is (zero? (:count (v/delta c {:workspace ws}))) "server cursor advanced")
    (testing "a given cursor (JSON text or map) reads from it and leaves the server cursor alone"
      (is (= 1 (:count (v/delta c {:workspace ws :cursor "{}"}))))
      (is (zero? (:count (v/delta c {:workspace ws :cursor "{\"a\": 1}"}))))
      (is (zero? (:count (v/delta c {:workspace ws :cursor {"a" 1}}))))
      (is (= {"a" 1} (get @(::cursors c) ["ling-a" ws]))))
    (testing "bounded"
      (doseq [k ["b" "c" "d"]] (v/put c {:workspace ws :key k :claim (apply str (repeat 300 k))}))
      (let [d (v/delta c {:workspace ws :cursor {} :max_entries 2})]
        (is (= 2 (:count d)))
        (is (:more? d))))
    (testing "refusals"
      (is (= :wm/invalid-param (:error (v/delta c {:workspace ws :cursor "[1 2]"}))))
      (is (= :wm/invalid-param (:error (v/delta c {:workspace ws :cursor {"a" "x"}}))))
      (is (= :wm/invalid-param (:error (v/delta c {:workspace ws :max_entries 0}))))
      (is (= :wm/invalid-param (:error (v/delta c {:workspace ws :max_chars "lots"})))))))

(deftest settle-consolidates-and-releases
  (let [c (ctx)
        r (v/put c {:workspace ws :key "plan" :claim "draft text"})
        s (v/settle c {:workspace ws :key "plan" :expected_revision (get-in r [:entry :revision])
                       :claim "final text" :run "run-9"})]
    (is (:ok? s))
    (is (= :settled (get-in s [:entry :status])))
    (is (= "final text" (get-in s [:entry :claim])))
    (is (= :queued (get-in s [:consolidation :status])) "consolidation runs after the answer")
    (is (= 1 (count @(::consolidated c))))
    (is (= [["ling-a" ws]] @(::released c)) "last live key settled: unsubscribed")
    (testing "a settled entry is immutable"
      (is (= :wm/terminal (:error (v/put c {:workspace ws :key "plan" :claim "x"
                                            :expected_revision (get-in s [:entry :revision])}))))
      (is (= :wm/terminal (:error (v/settle c {:workspace ws :key "plan"
                                               :expected_revision (get-in s [:entry :revision])})))))
    (testing "supersession at a new key"
      (is (:ok? (v/put c {:workspace ws :key "plan-2" :claim "redo"
                          :supersedes (get-in s [:entry :id])}))))))

(deftest settle-and-abandon-answer-before-the-consolidation
  ;; an earlier bug report: each settle took ~60 s because the
  ;; consolidation into long-term memory ran inline before the answer.
  (let [gate (promise) started (promise) queued (atom [])
        slow (reify ports/IConsolidation
               (consolidate! [_ e] (deliver started true) @gate {:ok? true :long-term-id "x" :key (:key e)}))
        c (ctx {:consolidator slow :submit! (fn [f] (swap! queued conj f))})
        r (v/put c {:workspace ws :key "k" :claim "x"})
        _ (v/put c {:workspace ws :key "k2" :claim "y"})
        s (deref (future (v/settle c {:workspace ws :key "k" :expected_revision 1})) 2000 ::timed-out)
        a (deref (future (v/abandon c {:workspace ws :key "k2" :expected_revision 1 :reason "no"})) 2000 ::timed-out)]
    (is (some? r))
    (is (not= ::timed-out s) "settle answered without waiting for the consolidation")
    (is (not= ::timed-out a) "abandon answered without waiting for the consolidation")
    (is (= :settled (get-in s [:entry :status])))
    (is (= :queued (get-in s [:consolidation :status])))
    (is (= 2 (count @queued)) "one consolidation queued per terminal entry")
    (is (not (realized? started)) "nothing consolidated before the answer")
    (deliver gate true)
    (is (= "k" (:key ((first @queued)))) "the queued job consolidates the settled entry")))

(deftest another-caller-never-takes-ownership-silently
  (let [a (ctx)
        b (merge a {:caller {:agent "ling-b"}})
        r1 (v/put a {:workspace ws :key "k" :claim "A" :run "run-a"})
        r2 (v/put b {:workspace ws :key "k" :claim "B edits" :expected_revision 1})]
    (is (:ok? r2))
    (is (= {:agent "ling-a"} (get-in r2 [:entry :owner])) "an update keeps the stored owner")
    (is (= {:run-id "run-a" :actor "ling-b"} (get-in r2 [:entry :provenance])) "the actor is recorded, the run id kept")
    (testing "an explicit reassignment moves the owner"
      (let [r3 (v/put b {:workspace ws :key "k" :claim "mine now" :expected_revision 2 :owner "ling-b"})]
        (is (= {:agent "ling-b"} (get-in r3 [:entry :owner])))))
    (testing "settle by another keeps owner and original run id, records the actor"
      (let [r (v/put a {:workspace ws :key "s" :claim "x" :run "run-a"})
            s (v/settle b {:workspace ws :key "s" :expected_revision 1})]
        (is (= {:agent "ling-a"} (get-in s [:entry :owner])))
        (is (= {:run-id "run-a" :actor "ling-b"} (get-in s [:entry :provenance])))))
    (testing "abandon with a run of its own still keeps the original run id"
      (v/put a {:workspace ws :key "ab" :claim "x" :run "run-a"})
      (let [s (v/abandon b {:workspace ws :key "ab" :expected_revision 1 :reason "no" :run "run-b"})]
        (is (= "run-a" (get-in s [:entry :provenance :run-id])))
        (is (= "ling-b" (get-in s [:entry :provenance :actor])))))
    (testing "the owner's own settle records no actor"
      (v/put a {:workspace ws :key "own" :claim "x"})
      (is (nil? (get-in (v/settle a {:workspace ws :key "own" :expected_revision 1}) [:entry :provenance :actor]))))
    (is (some? r1))))

(deftest settle-refusals
  (let [c (ctx)
        r (v/put c {:workspace ws :key "k" :claim "x"})
        rev (get-in r [:entry :revision])]
    (is (= :wm/missing-param (:error (v/settle c {:workspace ws :expected_revision rev}))))
    (is (= :wm/missing-param (:error (v/settle c {:workspace ws :key "k"}))))
    (is (= :wm/invalid-param (:error (v/settle c {:workspace ws :key "k" :expected_revision "x"}))))
    (is (= :wm/invalid-param (:error (v/settle c {:workspace ws :key "k" :expected_revision rev :claim " "}))))
    (is (= :wm/not-found (:error (v/settle c {:workspace ws :key "nope" :expected_revision 1}))))
    (is (= :wm/revision-conflict (:error (v/settle c {:workspace ws :key "k" :expected_revision 7}))))
    (testing "no consolidator: the entry still settles, the receipt names why"
      (let [c2 (ctx {:consolidator nil})
            r2 (v/put c2 {:workspace ws :key "k" :claim "x"})
            s2 (v/settle c2 {:workspace ws :key "k" :expected_revision (get-in r2 [:entry :revision])})]
        (is (:ok? s2))
        (is (= :wm/no-consolidator (get-in s2 [:consolidation :error])))))))

(deftest the-live-key-check-reads-with-a-bound
  (let [base (ref/make-store) log (atom [])
        store (reify ports/IWorkingMemoryStore
                (get-entry [_ w k] (ports/get-entry base w k))
                (put-cas! [_ e r] (ports/put-cas! base e r))
                (watch! [_ w k f] (ports/watch! base w k f))
                (delta-since [_ w c o]
                  (let [d (ports/delta-since base w c o)]
                    (swap! log conj {:opts o :n (count (:entries d))})
                    d)))
        b (ctx {:store store :caller {:agent "ling-b"}})
        a (merge b {:caller {:agent "ling-a"}})]
    (doseq [i (range 300)] (v/put b {:workspace ws :key (format "b%03d" i) :claim (apply str (repeat 1000 "x"))}))
    (v/put a {:workspace ws :key "a-1" :claim "one"})
    (v/put a {:workspace ws :key "a-2" :claim "two"})
    (reset! log [])
    (v/settle a {:workspace ws :key "a-1" :expected_revision 1})
    (is (seq @log))
    (is (every? #(pos-int? (get-in % [:opts :max-chars])) @log) "every read carries :max-chars")
    (is (<= (count @log) v/live-key-max-pages) "a bounded number of pages")
    (is (empty? @(::released a)) "a-2 is still live: not released")))

(deftest abandon-and-refusals
  (let [c (ctx)
        _ (v/put c {:workspace ws :key "keep" :claim "live"})
        r (v/put c {:workspace ws :key "k" :claim "x"})
        rev (get-in r [:entry :revision])]
    (is (= :wm/missing-param (:error (v/abandon c {:workspace ws :key "k" :expected_revision rev}))))
    (is (= :wm/missing-param (:error (v/abandon c {:workspace ws :key "k" :reason "why"}))))
    (is (= :wm/missing-param (:error (v/abandon c {:workspace ws :expected_revision rev :reason "why"}))))
    (let [a (v/abandon c {:workspace ws :key "k" :expected_revision rev :reason "dead end"})]
      (is (:ok? a))
      (is (= :abandoned (get-in a [:entry :status])))
      (is (= "dead end" (get-in a [:entry :claim])))
      (is (empty? @(::released c)) "another live key of the caller remains: still subscribed"))))

(deftest activate-verb
  (let [c (ctx)]
    (is (= ws (:workspace-id (v/activate c {:workspace ws}))))
    (is (= {:max-chars 6000 :hops 1 :caller "ling-a"} (:opts (v/activate c {:workspace ws}))))
    (is (= 2 (get-in (v/activate c {:workspace ws :hops 2}) [:opts :hops])))
    (is (= :wm/invalid-param (:error (v/activate c {:workspace ws :hops 3}))))
    (is (= :wm/invalid-param (:error (v/activate c {:workspace ws :max_chars -4}))))
    (is (= :wm/no-activator (:error (v/activate (ctx {:activator nil}) {:workspace ws}))))
    (is (= :wm/invalid-workspace (:error (v/activate c {:workspace "x"}))))))

(deftest caller-print-bindings-do-not-reach-the-store
  (testing "a write made under *print-length* 3 / *print-level* 1 stores the whole entry"
    (let [c (ctx)
          r (binding [*print-length* 3 *print-level* 1]
              (v/put c {:workspace ws :key "k" :claim (apply str (repeat 200 "x")) :run "r"}))]
      (is (:ok? r))
      (is (= 200 (count (get-in (v/get-entry c {:workspace ws :key "k"}) [:entry :claim])))))))

(deftest help-names-every-verb
  (let [h (:help (v/help nil nil))]
    (doseq [verb ["put" "get" "delta" "settle" "abandon" "activate"]]
      (is (str/includes? h (str "  " verb)) verb))))
