(ns hive-knowledge.audit.kondo-sync-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive.events.observer :as observer]
            [hive-knowledge.audit.kondo-sync :as ks]))

;; =============================================================================
;; Decision (pure)
;; =============================================================================

(deftest sync-decision-table
  (testing "ready when enabled, identified and outside the debounce window"
    (is (= {:sync? true :reason :ready}
           (ks/sync-decision {:project-id "p" :root "/tmp/p" :now-ms 100000
                              :last-sync-ms 0 :min-interval-ms 1000}))))
  (testing "disabled wins over everything"
    (is (= :disabled (:reason (ks/sync-decision {:project-id "p" :root "/tmp/p"
                                                 :enabled? false})))))
  (testing "an unidentified project never syncs"
    (is (= :no-project (:reason (ks/sync-decision {:project-id "" :root "/tmp/p"}))))
    (is (= :no-project (:reason (ks/sync-decision {:root "/tmp/p"}))))
    (is (= :no-root    (:reason (ks/sync-decision {:project-id "p"})))))
  (testing "debounced inside the window, ready on its boundary"
    (is (= :debounced (:reason (ks/sync-decision {:project-id "p" :root "/r"
                                                  :now-ms 500 :last-sync-ms 0
                                                  :min-interval-ms 1000}))))
    (is (= :ready (:reason (ks/sync-decision {:project-id "p" :root "/r"
                                              :now-ms 1000 :last-sync-ms 0
                                              :min-interval-ms 1000})))))
  (testing "a first-ever sync has no last-sync-ms and is not debounced"
    (is (= :ready (:reason (ks/sync-decision {:project-id "p" :root "/r"
                                              :now-ms 1}))))))

(deftest event->project-reads-the-payload
  (is (= {:project-id "hive-cache" :root "/home/x/hive-cache"}
         (ks/event->project
          {:coeffects {:event [:carto/scan-finished
                               {:project-id "hive-cache"
                                :root "/home/x/hive-cache"}]}})))
  (testing "root falls back to :directory then :scope"
    (is (= "/d" (:root (ks/event->project
                        {:coeffects {:event [:e {:project-id "p" :directory "/d"}]}}))))
    (is (= "/s" (:root (ks/event->project
                        {:coeffects {:event [:e {:project-id "p" :scope "/s"}]}})))))
  (testing "an empty payload yields nils, never blank strings"
    (is (= {:project-id nil :root nil}
           (ks/event->project {:coeffects {:event [:carto/scan-finished {}]}})))))

(deftest root-falls-back-to-project-id-resolution
  (testing "a payload with no root still reaches a decision"
    ;; :carto/scan-finished carried only :project-id before hive-carto emitted
    ;; :root; without the fallback every such scan decided :no-root silently.
    (let [ran (atom nil)
          ctx {:coeffects {:event [:carto/scan-finished
                                   {:project-id "ks-fallback-proj"}]}}]
      (with-redefs [ks/resolve-root (constantly "/tmp")]
        (is (= :ready (:reason (ks/handle-scan-finished!
                                ctx {:run (fn [f] (reset! ran f))})))))
      (is (some? @ran) "a sync was scheduled")))
  (testing "an unresolvable project-id still decides :no-root"
    (with-redefs [ks/resolve-root (constantly nil)]
      (is (= :no-root (:reason (ks/handle-scan-finished!
                                {:coeffects {:event [:carto/scan-finished
                                                     {:project-id "ks-nowhere"}]}}
                                {:run (fn [_])})))))))

;; =============================================================================
;; Boundary — effects injected, no shelling out
;; =============================================================================

(defn- effects
  "Stub effects. `errs` is the sequence of error counts successive previews
   report; records what ran into `log`."
  [errs log]
  (let [remaining (atom errs)]
    {:preview       (fn [_] (let [e (first @remaining)]
                              (swap! remaining rest)
                              (swap! log conj [:preview e])
                              {:errors e}))
     :copy-configs! (fn [_] (swap! log conj [:copy]) true)
     :heal!         (fn [_] (swap! log conj [:heal]) {:status :applied})}))

(deftest clean-project-does-no-work
  (let [log (atom [])
        r   (ks/sync! "/any" (effects [0] log))]
    (is (= {:status :clean :errors 0} r))
    (is (= [[:preview 0]] @log) "no copy, no heal when lint is already clean")))

(deftest exported-configs-resolve-errors-without-healing
  (let [log (atom [])
        r   (ks/sync! "/any" (effects [8 0] log))]
    (is (= :synced (:status r)))
    (is (= 8 (:errors-before r)))
    (is (= [[:preview 8] [:copy] [:preview 0]] @log) "heal is not reached")))

(deftest heal-runs-only-on-what-copying-left-behind
  (let [log (atom [])
        r   (ks/sync! "/any" (effects [8 3 1] log))]
    (is (= :healed (:status r)))
    (is (= {:status :applied} (:heal r)))
    (is (= 1 (:errors-after r)))
    (is (= [[:preview 8] [:copy] [:preview 3] [:heal] [:preview 1]] @log))))

;; =============================================================================
;; Observer contract
;; =============================================================================

(deftest observer-observes-only-scan-finished
  (let [o (ks/->KondoSyncObserver ::t)]
    (is (observer/observes? o :carto/scan-finished))
    (is (not (observer/observes? o :carto/scan-started)))
    (is (not (observer/observes? o :some/other-event)))))

(deftest install-registers-and-uninstall-removes
  (observer/clear-observers!)
  (ks/install!)
  (is (= 1 (count (observer/select-observers (observer/observers)
                                             :carto/scan-finished))))
  (ks/uninstall!)
  (is (empty? (observer/select-observers (observer/observers)
                                         :carto/scan-finished)))
  (observer/clear-observers!))

(deftest disabled-observer-decides-not-to-sync
  (let [ran (atom false)]
    (ks/set-enabled! false)
    (try
      (let [d (ks/handle-scan-finished!
               {:coeffects {:event [:carto/scan-finished
                                    {:project-id "p" :root "/tmp"}]}}
               {:run (fn [_] (reset! ran true))})]
        (is (= :disabled (:reason d)))
        (is (false? @ran) "nothing is scheduled when disabled"))
      (finally (ks/set-enabled! true)))))

(deftest sync-is-scheduled-off-thread-and-debounced
  (let [scheduled (atom 0)
        ctx {:coeffects {:event [:carto/scan-finished
                                 {:project-id "ks-test-proj" :root "/tmp"}]}}
        run (fn [_] (swap! scheduled inc))]
    (is (:sync? (ks/handle-scan-finished! ctx {:run run})))
    (is (= 1 @scheduled))
    (testing "an immediate second scan of the same project is debounced"
      (is (not (:sync? (ks/handle-scan-finished! ctx {:run run}))))
      (is (= 1 @scheduled)))))
