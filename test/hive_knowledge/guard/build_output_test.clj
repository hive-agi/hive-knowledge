;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.build-output-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-knowledge.guard.build-output :as build]
            [hive-test.trifecta :refer [deftrifecta]]
            [clojure.string :as str]
            [hive-guard.core.engine :as engine]))

(defn- worktree [state name bytes]
  {:path "/wt" :branch "feature" :state state :locked? false :active? false
   :outputs [{:name name :path (str "/wt/" name) :bytes bytes
              :tracked? false :untracked? true :age-ms 1234}]})

(def ^:private cases
  {:merged     {:worktrees [(worktree :merged-not-deleted "target" 200000000)]}
   :unmerged   {:worktrees [(worktree :unmerged "target" 200000000)]}
   :small      {:worktrees [(worktree :merged-not-deleted "target" 7)]}
   :tracked    {:worktrees [(assoc-in (worktree :merged-not-deleted "target" 200000000)
                                     [:outputs 0 :tracked?] true)]}
   :not-untracked {:worktrees [(assoc-in (worktree :merged-not-deleted "target" 200000000)
                                        [:outputs 0 :untracked?] false)]}
   :unknown-untracked {:worktrees [(update-in (worktree :merged-not-deleted "target" 200000000)
                                             [:outputs 0] dissoc :untracked?)]}
   :probe-failed {:worktrees [] :probe-errors [{:probe-error :git-timeout :worktree "/wt"}]}
   :locked     {:worktrees [(assoc (worktree :merged-not-deleted "target" 200000000) :locked? true)]}
   :active     {:worktrees [(assoc (worktree :merged-not-deleted "target" 200000000) :active? true)]}
   :other-dir  {:worktrees [(worktree :merged-not-deleted "database" 200000000)]}
   :empty      {:worktrees []}})

(def ^:private gen-description
  (gen/let [state (gen/elements [:merged-not-deleted :unmerged :in-flight nil])
            name (gen/elements ["target" ".cpcache" "classes" ".shadow-cljs" "node_modules" "zig-out" "data"])
            bytes (gen/choose 0 300000000)
            tracked? gen/boolean
            locked? gen/boolean
            active? gen/boolean]
    {:worktrees [(-> (worktree state name bytes)
                     (assoc :locked? locked? :active? active?)
                     (assoc-in [:outputs 0 :tracked?] tracked?))]}))

(deftrifecta stale-output-contract
  hive-knowledge.guard.build-output/stale-output
  {:golden-path "test/golden/guard/stale-build-output.edn"
   :cases cases
   :gen gen-description
   :pred (fn [{:keys [verdict stale probe-errors]}]
           (and (= verdict (cond (seq probe-errors) :could-not-look
                                 (seq stale) :block :else :allow))
                (every? #(and (= :merged-branch-build-output (:reason %))
                              (<= build/minimum-bytes (:bytes %))) stale)))
   :num-tests 100
   :mutations [["always-allow" (fn [_] {:verdict :allow :stale []})]
               ["always-block" (fn [_] {:verdict :block :stale [{:path "/wt/target"}]})]]})

(deftest boundary-probes-are-injected-and-read-only
  (let [calls (atom [])
        ports {:worktrees (fn [sid] (swap! calls conj [:worktrees sid])
                            [(assoc (worktree :merged-not-deleted "target" 200000000)
                                    :worktree "/wt")])
               :outputs (fn [path tracked? now]
                          (swap! calls conj [:outputs path now])
                          (is (false? (tracked? path "target")))
                          (:outputs (worktree :merged-not-deleted "target" 200000000)))
               :tracked? (fn [_ _] false)
               :locked? (fn [_] false) :active? (fn [_] false) :now-ms (constantly 42)}]
    (is (= :block (:verdict (build/inspect ports "session"))))
    (is (= [[:worktrees "session"] [:outputs "/wt" 42]] @calls))
    (is (= :could-not-look (:verdict (build/inspect (assoc ports :active? (constantly nil)) "session"))))
    (is (= "/wt" (-> (build/inspect (assoc ports :active? (constantly nil)) "session")
                        :probe-errors first :worktree)))
    (is (= :could-not-look (:verdict (build/inspect (assoc ports :outputs (fn [& _] nil)) "session"))))
    (is (= :could-not-look (:verdict (build/inspect (assoc ports :worktrees (constantly nil)) "session"))))
    (is (= :could-not-look (:verdict (build/inspect (assoc ports :outputs
                                                    (fn [& _] [{:probe-error :git-timeout :worktree "/wt"}]))
                                              "session"))))
    (is (= :allow (:verdict (build/inspect (assoc ports :worktrees
                                                  (fn [_] [(assoc (worktree :unmerged "target" 200000000)
                                                                  :worktree "/wt")])) "session"))))))

(deftest filesystem-inventory-bounds-depth-and-does-not-follow-links
  (let [root (java.nio.file.Files/createTempDirectory "build-output-test" (make-array java.nio.file.attribute.FileAttribute 0))
        target (.resolve root "target")]
    (try
      (java.nio.file.Files/createDirectory target (make-array java.nio.file.attribute.FileAttribute 0))
      (loop [p target n 0]
        (if (= n 17)
          (java.nio.file.Files/write (.resolve p "payload") (byte-array 10)
                                     (make-array java.nio.file.OpenOption 0))
          (recur (java.nio.file.Files/createDirectory (.resolve p "nested")
                                                      (make-array java.nio.file.attribute.FileAttribute 0))
                 (inc n))))
      (let [output (first (build/filesystem-outputs (str root) (fn [_ _] false) (System/currentTimeMillis)))]
        (is (= 0 (:bytes output)))
        (is (true? (:size-truncated? output)))
        (is (true? (:untracked? output))))
      (finally
        (with-open [paths (java.nio.file.Files/walk root (make-array java.nio.file.FileVisitOption 0))]
          (doseq [p (reverse (vec (iterator-seq (.iterator paths))))]
            (java.nio.file.Files/delete p)))))))

(def ^:private mib (* 1024 1024))
(def ^:private gib (* 1024 mib))

(def ^:private disk-cases
  (let [small (worktree :merged-not-deleted "target" (* 20 mib))]
    {:small-ample-disk   {:worktrees [small] :disk {:free-bytes (* 50 gib)}}
     :small-low-disk     {:worktrees [small] :disk {:free-bytes (* 2 gib)}}
     :small-unknown-disk {:worktrees [small] :disk {:free-bytes nil}}
     :tiny-low-disk      {:worktrees [(worktree :merged-not-deleted "target" 7)]
                          :disk {:free-bytes (* 2 gib)}}
     :unmerged-low-disk  {:worktrees [(worktree :unmerged "target" (* 20 mib))]
                          :disk {:free-bytes (* 2 gib)}}
     :locked-low-disk    {:worktrees [(assoc small :locked? true)] :disk {:free-bytes (* 2 gib)}}
     :tracked-low-disk   {:worktrees [(assoc-in small [:outputs 0 :tracked?] true)]
                          :disk {:free-bytes (* 2 gib)}}}))

(def ^:private gen-disk-description
  (gen/let [state (gen/elements [:merged-not-deleted :unmerged])
            bytes (gen/choose 0 300000000)
            free (gen/one-of [(gen/return nil) (gen/choose 0 (* 40 1024 1024 1024))])
            locked? gen/boolean
            tracked? gen/boolean]
    {:worktrees [(-> (worktree state "target" bytes)
                     (assoc :locked? locked?)
                     (assoc-in [:outputs 0 :tracked?] tracked?))]
     :disk {:free-bytes free}}))

(deftrifecta stale-output-low-disk-contract
  hive-knowledge.guard.build-output/stale-output
  {:golden-path "test/golden/guard/stale-build-output-disk.edn"
   :cases disk-cases
   :gen gen-disk-description
   :pred (fn [{:keys [verdict stale]}]
           (and (contains? #{:block :allow} verdict)
                (= verdict (if (seq stale) :block :allow))
                (every? #(<= build/low-disk-minimum-bytes (:bytes %)) stale)
                (every? #(= "feature" (:branch %)) stale)))
   :num-tests 100
   :mutations [["always-allow" (fn [_] {:verdict :allow :stale []})]
               ["always-block" (fn [_] {:verdict :block :stale [{:path "/wt/target" :bytes 1}]})]]})

(deftest low-disk-lowers-the-size-bar-only-for-safe-output
  (let [verdict (fn [k] (:verdict (build/stale-output (disk-cases k))))]
    (is (= :allow (verdict :small-ample-disk)))
    (is (= :allow (verdict :small-unknown-disk)))
    (is (= :block (verdict :small-low-disk)))
    (is (= :allow (verdict :tiny-low-disk)))
    (is (= :allow (verdict :unmerged-low-disk)))
    (is (= :allow (verdict :locked-low-disk)))
    (is (= :allow (verdict :tracked-low-disk)))
    (is (false? (build/low-disk? nil)))
    (is (true? (build/low-disk? 0)))
    (is (false? (build/low-disk? build/low-disk-free-bytes)))))

(deftest inspect-feeds-the-smallest-free-space-into-the-verdict
  (let [ports {:worktrees (fn [_] [(assoc (worktree :merged-not-deleted "target" (* 20 mib))
                                          :worktree "/wt")])
               :outputs (fn [_ _ _] (:outputs (worktree :merged-not-deleted "target" (* 20 mib))))
               :tracked? (fn [_ _] false) :locked? (fn [_] false) :active? (fn [_] false)
               :now-ms (constantly 1)}]
    (is (= :allow (:verdict (build/inspect (assoc ports :free-bytes (constantly (* 50 gib))) "s"))))
    (is (= :allow (:verdict (build/inspect ports "s"))))
    (is (= :allow (:verdict (build/inspect (assoc ports :free-bytes (constantly nil)) "s"))))
    (is (= :block (:verdict (build/inspect (assoc ports :free-bytes (constantly (* 2 gib))) "s"))))))

(deftest rm-command-quotes-the-path-exactly
  (is (= "rm -rf -- '/wt/target'" (build/rm-command "/wt/target")))
  (is (= "rm -rf -- '/w t/it'\\''s/target'" (build/rm-command "/w t/it's/target"))))

(deftest summary-names-dir-size-command-and-free-disk
  (let [result (build/stale-output
                {:worktrees [(worktree :merged-not-deleted "target" (* 200 mib))]
                 :disk {:free-bytes (* 2 gib)}})
        text (build/summary result)]
    (is (str/includes? text "/wt :: target 200 MiB"))
    (is (str/includes? text "rm -rf -- '/wt/target'"))
    (is (str/includes? text "free disk: 2048 MiB (LOW"))
    (is (nil? (build/summary {:stale []})))))

(defn- stop-event [sid]
  {:guard/phase :stop :guard/harness :claude-code :session/id sid})

(def ^:private stop-ports
  {:worktrees (fn [_] [(assoc (worktree :merged-not-deleted "target" (* 200 mib))
                              :worktree "/wt")])
   :outputs (fn [_ _ _] (:outputs (worktree :merged-not-deleted "target" (* 200 mib))))
   :tracked? (fn [_ _] false) :locked? (fn [_] false) :active? (fn [_] false)
   :now-ms (constantly 1) :free-bytes (constantly (* 40 gib))})

(deftest enrich-attaches-findings-only-at-stop
  (let [ev (stop-event "s")
        enriched (build/enrich ev stop-ports)
        pre (assoc ev :guard/phase :pre-tool)]
    (is (= 1 (count (:build/stale-output enriched))))
    (is (str/includes? (:build/stale-summary enriched) "rm -rf -- '/wt/target'"))
    (is (= pre (build/enrich pre stop-ports)))
    (is (= (dissoc ev :session/id) (build/enrich (dissoc ev :session/id) stop-ports)))
    (is (= ev (build/enrich ev (assoc stop-ports :locked? (constantly true)))))
    (is (= ev (build/enrich ev (assoc stop-ports :worktrees (fn [_] [])))))))

(deftest enrich-is-total-and-reports-could-not-look-separately
  (let [ev (stop-event "s")
        broken (build/enrich ev (assoc stop-ports :worktrees (fn [_] (throw (ex-info "boom" {})))))
        unknown (build/enrich ev (assoc stop-ports :active? (constantly nil)))
        throwing (build/enrich ev (assoc stop-ports :now-ms (fn [] (throw (ex-info "clock" {})))))
        empty-ports (build/enrich ev {})]
    (is (nil? (:build/stale-output broken)))
    (is (seq (:build/could-not-look broken)))
    (is (nil? (:build/stale-output unknown)))
    (is (str/includes? (:build/probe-summary unknown) "/wt :: liveness-unknown"))
    (is (nil? (:build/stale-output throwing)) "a throwing probe never becomes a block")
    (is (seq (:build/could-not-look throwing)))
    (is (nil? (:build/stale-output empty-ports)) "an empty port map never blocks")
    (is (seq (:build/could-not-look empty-ports)) "and says it could not look")))

(deftest stop-rule-blocks-with-dir-size-and-rm-command
  (let [block {:rule/id :guard/stale-build-output-at-stop :rule/phases #{:stop}
               :rule/match {:match/pred :pred/stale-build-output}
               :rule/verdict :deny :rule/reason "clean build output"
               :rule/detail :build/stale-summary}
        warn  {:rule/id :guard/build-output-unknown-at-stop :rule/phases #{:stop}
               :rule/match {:match/pred :pred/build-output-unknown}
               :rule/verdict :warn :rule/reason "could not look"
               :rule/detail :build/probe-summary}
        run   (fn [ports] (engine/decide [block warn] (build/enrich (stop-event "s") ports)))
        d     (run stop-ports)]
    (is (= :deny (:guard/verdict d)))
    (is (str/includes? (:guard/reason d) "clean build output"))
    (is (str/includes? (:guard/reason d) "/wt :: target 200 MiB"))
    (is (str/includes? (:guard/reason d) "rm -rf -- '/wt/target'"))
    (is (= :allow (:guard/verdict (run (assoc stop-ports :locked? (constantly true))))))
    (let [w (run (assoc stop-ports :active? (constantly nil)))]
      (is (= :warn (:guard/verdict w)))
      (is (str/includes? (:guard/reason w) "liveness-unknown")))
    (is (= :allow (:guard/verdict (engine/decide [block warn] (stop-event "s")))))))
