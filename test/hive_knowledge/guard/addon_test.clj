;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.addon-test
  "Contract tests for the projection registry, the :mcp projection and the
   `decide` seam.

   The property that carries the subsystem is that `decide` is TOTAL: no
   payload, and no failure of the guard itself, may produce nil or an
   exception at a harness's dispatch point. The second property is that a
   allow-because-nobody-judged is DISTINGUISHABLE from an allow-because-judged
   — every un-judged path is stamped `:guard/enforcing? false` and counted, so
   a disarmed guard cannot pass for a permissive one."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.protocol :as proto]
            [hive-knowledge.guard.addon :as ga]
            [hive-knowledge.guard.projection.mcp :as mcp]
            [hive-guard.core.registry :as registry]
            [hive-guard.core.source :as source]
            [hive-spi.guard.ports :as gp]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :as trifecta :refer [deftrifecta]]
            [hive-knowledge.guard.isolated-ledger :as il]))

;;; ===========================================================================
;;; Fixture — the registry is process-global, so snapshot and restore it
;;; ===========================================================================

(use-fixtures :each
  ;; Two globals to protect. The ledger DEFAULT is the user's real file:
  ;; `il/isolated-ledger` rebinds it for every test here, present and future.
  ;; The projection registry is this addon's own state: snapshot and restore.
  il/isolated-ledger
  ;; The carried-over rule snapshot is process-global too: a test that boots
  ;; rules must not seed the next test's cold source.
  (fn [f] (ga/clear-snapshot!) (try (f) (finally (ga/clear-snapshot!))))
  (fn [f]
    (let [snapshot (mapv registry/projection (registry/harnesses))]
      (try
        (f)
        (finally
          (registry/clear!)
          (run! registry/register! snapshot))))))

(def ^:private test-rules
  [{:rule/id :t/deny-sed
    :rule/phases #{:pre-tool}
    :rule/match {:match/tool ["Bash" "mcp__hive__bash"]
                 :match/input-pattern "sed"
                 :match/pred :pred/argv-match
                 :match/argv ["sed" "-i"]}
    :rule/verdict :deny
    :rule/reason "structural edits go through carto"
    :rule/citations ["20260529133309-1805d6d4"]}
   {:rule/id :t/warn-grep
    :rule/phases #{:pre-tool}
    :rule/match {:match/tool ["Bash"] :match/input-pattern "grep"}
    :rule/verdict :warn
    :rule/reason "prefer carto search"}])

(defn- with-booted*
  "Boot a GuardAddon over `sources` in `mode`, call `f`, always shut it down.

   `:ledger-path false` because the addon's DEFAULT is a real file under the
   user's config dir. A test that took the default would append to the live
   ledger, which is the shared-system touch the isolation axiom forbids."
  ([sources f] (with-booted* sources :enforce f))
  ([sources mode f]
   (let [a (ga/make-addon)]
     (try
       (proto/initialize! a {:sources sources :mode mode :ledger-path false})
       (f a)
       (finally (proto/shutdown! a))))))

(defn- with-guard
  "Boot over the inline `test-rules` in :enforce and call `f` with the addon."
  [f]
  (with-booted* [(source/make-inline-source :source/test test-rules)] f))

(deftest evaluation-failure-keeps-rule-tool-message-and-time
  (let [a (ga/make-addon)
        p (str (System/getProperty "java.io.tmpdir") "/guard-gap-" (System/nanoTime) ".ednl")
        bad (reify gp/IGuardRuleSource
              (source-id [_] :test/failing)
              (load-rules [_] []))]
    (try
      (proto/initialize! a {:sources [bad] :ledger-path p})
      (is (= p (:ledger-path (ga/status))))
      (let [g (reify gp/IGuard
                (evaluate [_ _] (throw (ex-info "predicate failed" {:rule/id :test/broken})))
                (rules [_] [{:rule/id :test/broken}])
                (refresh! [_] {}))]
        (reset! (var-get (ns-resolve 'hive-knowledge.guard.addon 'guard*)) g)
        (let [d (ga/evaluate-event {:tool/name "Bash" :guard/phase :pre-tool})
              {:keys [gaps gap-records]} (ga/status)
              record (last gap-records)]
          (is (= :deny (:guard/verdict d)) "a guard that threw refuses the call")
          (is (= :guard/error (:guard/rule-id d)))
          (is (true? (:guard/fail-closed? d)))
          (is (= {:evaluation-failed 1} gaps) "the failure is counted")
          (is (= :evaluation-failed (:kind record)))
          (is (= :test/broken (:rule-id record)))
          (is (= "Bash" (:tool record)))
          (is (= "predicate failed" (:ex-message record)))
          (is (pos-int? (:at record)))))
      (finally (proto/shutdown! a)
               (clojure.java.io/delete-file (clojure.java.io/file p) true)))))

(deftest huge-gap-message-and-tool-do-not-fill-the-ring
  (let [huge (apply str (repeat 100000 "x"))
        record (last (ga/append-gap-record [] {:ex-message huge :tool huge :at 1}))]
    (is (= 1024 (count (:ex-message record))))
    (is (= 1024 (count (:tool record))))
    (is (= (subs huge 0 1024) (:ex-message record)))))

(deftrifecta gap-ring-retains-last-128
  hive-knowledge.guard.addon/append-gap-record
  {:golden-path "test/golden/guard/gap-ring.edn"
   :apply? true
   :cases {:empty [[] {:kind :evaluation-failed :rule-id :rule/a :tool "Bash" :ex-message "bad" :at 1}]
           :overfull [(mapv (fn [n] {:at n}) (range 128)) {:at 128}]}
   :xf (fn [records] {:size (count records) :first (first records) :last (last records)})
   :gen (gen/tuple (gen/vector (gen/hash-map :at gen/nat) 0 140)
                   (gen/hash-map :at gen/nat))
   :pred (fn [records] (and (vector? records) (<= (count records) 128)))
   :num-tests 50
   :mutations [["unbounded" (fn [records record] (conj (vec records) record))]
               ["drops-newest" (fn [records _] (vec (take-last 128 records)))]]})

(deftest audit-reports-the-live-rule-set-and-nil-when-no-guard-is-live
  (with-guard
    (fn [_]
      (let [report (ga/audit!)]
        (is (= 2 (:rules report)))
        (is (= [] (:failed report)))
        (is (= #{:t/deny-sed :t/warn-grep} (set (:unexampled report)))))))
  (is (nil? (ga/audit!))))

(defn- with-shadow
  "Boot over the inline `test-rules` in :shadow and call `f` with the addon."
  [f]
  (with-booted* [(source/make-inline-source :source/test test-rules)] :shadow f))

(defn- sed-call [] {:tool "Bash" :input {:command "sed -i 's/a/b/' src/foo.clj"}})

;;; ===========================================================================
;;; Registry — the OPEN set
;;; ===========================================================================

(deftest registry-round-trips-a-projection
  (registry/clear!)
  (let [p (mcp/make-projection)]
    (is (= :mcp (registry/register! p)))
    (is (identical? p (registry/projection :mcp)))
    (is (= [:mcp] (registry/harnesses)))
    (is (= :mcp (registry/unregister! :mcp)))
    (is (nil? (registry/projection :mcp)))
    (is (nil? (registry/unregister! :mcp)))))

(deftest registering-replaces-rather-than-duplicates
  (registry/clear!)
  (registry/register! (mcp/make-projection))
  (let [second-p (mcp/make-projection)]
    (registry/register! second-p)
    (is (= [:mcp] (registry/harnesses))
        "re-registering a harness must not grow the registry")
    (is (identical? second-p (registry/projection :mcp)))))

(deftest registering-a-non-projection-is-fail-loud
  (doseq [bad [nil "projection" {:harness-id :mcp} 42]]
    (let [ex (try (registry/register! bad) (catch Exception e e))]
      (is (instance? clojure.lang.ExceptionInfo ex)
          (str "expected a throw for " (pr-str bad)))
      (is (= :guard/invalid-projection (:error (ex-data ex)))))))

;;; ===========================================================================
;;; The :mcp projection
;;; ===========================================================================

(deftest mcp-decodes-a-dispatch-context-into-a-guard-event
  (let [p (mcp/make-projection)]
    (testing "a tool call defaults to :pre-tool and is stamped :mcp"
      (is (= {:guard/phase :pre-tool
              :guard/harness :mcp
              :tool/name "Bash"
              :tool/input {:command "ls"}
              :cwd "/tmp"}
             (gp/decode-event p {:tool "Bash" :input {:command "ls"} :cwd "/tmp"}))))
    (testing "optional context appears only when carried"
      (is (= {:guard/phase :pre-tool :guard/harness :mcp :tool/name "Bash"}
             (gp/decode-event p {:tool "Bash"}))))
    (testing "a session start needs no tool"
      (is (= {:guard/phase :session-start :guard/harness :mcp :session/trigger :startup}
             (gp/decode-event p {:phase :session-start :trigger :startup}))))))

(deftest mcp-returns-nil-for-a-moment-it-does-not-map
  (let [p (mcp/make-projection)]
    (testing "nil means NOT OUR EVENT, which the seam reads as allow"
      (is (nil? (gp/decode-event p {:phase :stop})))
      (is (nil? (gp/decode-event p {:phase :prompt-submit :prompt "hi"})))
      (is (nil? (gp/decode-event p "not a map")))
      (is (nil? (gp/decode-event p nil))))))

(deftest mcp-throws-when-a-guarded-moment-cannot-be-read
  (let [p (mcp/make-projection)]
    (doseq [raw [{:phase :pre-tool} {:tool ""} {:tool "  "} {:phase :post-tool :tool nil}]]
      (let [ex (try (gp/decode-event p raw) (catch Exception e e))]
        (is (instance? clojure.lang.ExceptionInfo ex)
            (str "a tool phase with no tool name must fail loudly: " (pr-str raw)))
        (is (= :guard/undecodable-event (:error (ex-data ex))))))))

(deftest mcp-encode-is-identity-and-installs-nothing
  (let [p (mcp/make-projection)
        d {:guard/verdict :deny :guard/reason "no"}]
    (is (identical? d (gp/encode-decision p d))
        "an in-process gate reads the decision directly")
    (is (= [] (:files (gp/render-config p []))))
    (is (seq (:notes (gp/render-config p []))))))

;;; ===========================================================================
;;; The seam
;;; ===========================================================================

(deftest the-seam-denies-and-cites-the-axiom
  (with-guard
    (fn [_]
      (let [d (ga/decide :mcp (sed-call))]
        (is (= :deny (:guard/verdict d)))
        (is (= :t/deny-sed (:guard/rule-id d)))
        (is (= ["20260529133309-1805d6d4"] (:guard/citations d))
            "a deny must point at the entry that justifies it")
        (is (true? (:guard/enforcing? d)))
        (is (ga/denied? d))))))

(deftest the-seam-warns-without-refusing
  (with-guard
    (fn [_]
      (let [d (ga/decide :mcp {:tool "Bash" :input {:command "grep -r x src/"}})]
        (is (= :warn (:guard/verdict d)))
        (is (not (ga/denied? d)))
        (is (true? (:guard/enforcing? d)))))))

(deftest an-unmatched-call-is-allowed-BY-a-live-guard
  (with-guard
    (fn [_]
      (let [d (ga/decide :mcp {:tool "mcp__hive__memory" :input {:command "query"}})]
        (is (= :allow (:guard/verdict d)))
        (is (true? (:guard/enforcing? d))
            "an allow a guard actually judged is not a gap")
        (is (nil? (:guard/gap d)))
        (is (empty? (:gaps (ga/status))))))))

(deftest a-moment-the-projection-does-not-map-is-judged-not-skipped
  (with-guard
    (fn [_]
      (let [d (ga/decide :mcp {:phase :stop})]
        (is (= :allow (:guard/verdict d)))
        (is (true? (:guard/enforcing? d))
            "decode returning nil is a live guard saying 'not my moment'")
        (is (empty? (:gaps (ga/status))))))))

;;; ===========================================================================
;;; Gaps — an allow nobody judged must not read as permission
;;; ===========================================================================

(deftest an-unregistered-harness-is-a-GAP-not-a-permission
  (with-guard
    (fn [_]
      (let [d (ga/decide :some-vendor (sed-call))]
        (is (= :allow (:guard/verdict d)))
        (is (false? (:guard/enforcing? d)))
        (is (= :no-projection (:guard/gap d)))
        (is (= 1 (get-in (ga/status) [:gaps :no-projection])))))))

(deftest an-absent-guard-is-a-GAP-not-a-permission
  (registry/clear!)
  (registry/register! (mcp/make-projection))
  (let [d (ga/decide :mcp (sed-call))]
    (is (= :allow (:guard/verdict d)))
    (is (false? (:guard/enforcing? d)))
    (is (= :no-guard (:guard/gap d))
        "a tool call that reached an uninitialized guard was never judged")))

(deftest an-undecodable-payload-is-a-gap-never-a-throw
  (with-guard
    (fn [_]
      (let [d (ga/decide :mcp {:phase :pre-tool :input {:command "sed -i x"}})]
        (is (= :allow (:guard/verdict d)))
        (is (false? (:guard/enforcing? d)))
        (is (= :undecodable-event (:guard/gap d)))
        (is (= 1 (get-in (ga/status) [:gaps :undecodable-event])))))))

(deftest decide-is-total
  (with-guard
    (fn [_]
      (doseq [raw [nil "" {} [] 42 :kw
                   {:tool nil} {:tool ""} {:phase :nope} {:phase :nope :tool "x"}
                   {:tool "Bash" :input nil} {:tool "Bash" :input "not-a-map"}
                   {:tool "Bash" :input {:command nil}}]]
        (let [d (try (ga/decide :mcp raw) (catch Throwable t {::threw t}))]
          (is (nil? (::threw d)) (str "decide threw on " (pr-str raw)))
          (is (map? d) (str "decide returned a non-map for " (pr-str raw)))
          (is (contains? #{:allow :warn :deny} (:guard/verdict d))
              (str "decide returned no verdict for " (pr-str raw))))))))

;;; ===========================================================================
;;; Liveness — a guard enforcing nothing must not report itself healthy
;;; ===========================================================================

(deftest a-guard-with-no-rules-reports-degraded
  (with-booted*
    [(source/make-inline-source :source/empty [])]
    (fn [a]
      (is (false? (ga/armed?)))
      (is (zero? (ga/rule-count)))
      (is (= :degraded (:status (proto/health a)))
          "zero rules is indistinguishable at the call site from a permissive guard"))))

(deftest a-loaded-guard-reports-ok-and-its-rule-count
  (with-guard
    (fn [a]
      (is (true? (ga/armed?)))
      (is (= 2 (ga/rule-count)))
      (let [h (proto/health a)]
        (is (= :ok (:status h)))
        (is (= 2 (get-in h [:details :rules])))
        (is (= [:mcp] (get-in h [:details :harnesses])))
        (is (= [:source/test] (get-in h [:details :sources])))))))

(deftest a-gap-degrades-health
  (with-guard
    (fn [a]
      (is (= :ok (:status (proto/health a))))
      (ga/decide :nobody (sed-call))
      (is (= :degraded (:status (proto/health a)))
          "events allowed without being judged must surface in health"))))

(deftest shadow-mode-records-what-it-would-have-refused-and-allows-it
  (with-shadow
    (fn [_]
      (let [d (ga/decide :mcp (sed-call))]
        (is (= :allow (:guard/verdict d))
            "shadow must not interrupt the session")
        (is (true? (:guard/shadowed? d)))
        (is (= :deny (:guard/would-verdict d))
            "the verdict :enforce would have returned is preserved")
        (is (= :t/deny-sed (:guard/rule-id d))
            "the rule that would have refused is still named")
        (is (true? (:guard/enforcing? d))
            "a shadowed call WAS judged — it is not a gap")
        (is (= {:t/deny-sed 1} (:shadowed (ga/status)))
            "what shadow would have refused is the evidence for enabling enforce")))))

(deftest the-shadow-counts-carry-the-window-they-were-counted-over
  (testing "a count with no window cannot be told from a count just cleared"
    (with-shadow
      (fn [_]
        (let [before (:counting-since (ga/status))]
          (is (number? before)
              "status must say when THIS ledger started")
          (is (<= (long before) (System/currentTimeMillis)))
          (ga/decide :mcp (sed-call))
          (is (= before (:counting-since (ga/status)))
              "the window is the ledger's start, not the last event"))))
    (testing "and a re-initialized addon starts a NEW window, with empty counts"
      (let [first-since (atom nil)]
        (with-shadow (fn [_] (ga/decide :mcp (sed-call))
                       (reset! first-since (:counting-since (ga/status)))))
        (with-shadow (fn [_]
                       (let [s (ga/status)]
                         (is (= {} (:shadowed s))
                             "initialize! clears the ledger")
                         (is (>= (long (:counting-since s)) (long @first-since))
                             "so the window it is read against must move too"))))))))

(deftest shadow-does-not-touch-warn-or-allow
  (with-shadow
    (fn [_]
      (let [w (ga/decide :mcp {:tool "Bash" :input {:command "grep -r x src/"}})
            a (ga/decide :mcp {:tool "mcp__hive__memory" :input {:command "query"}})]
        (is (= :warn (:guard/verdict w)) "a warn already refuses nothing")
        (is (nil? (:guard/shadowed? w)))
        (is (= :allow (:guard/verdict a)))
        (is (nil? (:guard/shadowed? a)))
        (is (empty? (:shadowed (ga/status)))
            "only a downgraded DENY is recorded as shadowed")))))

(deftest enforce-mode-actually-refuses
  (with-guard
    (fn [_]
      (let [d (ga/decide :mcp (sed-call))]
        (is (= :deny (:guard/verdict d)))
        (is (nil? (:guard/shadowed? d)))
        (is (empty? (:shadowed (ga/status))))))))

(deftest the-mode-defaults-to-shadow
  (with-booted*
    [(source/make-inline-source :source/test test-rules)]
    nil
    (fn [_]
      (is (= :shadow (ga/mode))
          "an unconfigured guard observes; it does not start refusing on its own")
      (is (= :allow (:guard/verdict (ga/decide :mcp (sed-call))))))))

(deftest an-unknown-mode-is-fail-loud
  (doseq [bad [:enforcing :off nil "enforce"]]
    (let [ex (try (ga/set-mode! bad) (catch Exception e e))]
      (is (instance? clojure.lang.ExceptionInfo ex)
          (str "expected a throw for mode " (pr-str bad)))
      (is (= :guard/invalid-mode (:error (ex-data ex)))
          "a mode nobody recognises must not silently become the permissive one"))))

;;; ===========================================================================
;;; Lifecycle
;;; ===========================================================================

(deftest shutdown-drops-the-guard-and-its-projection
  (let [a (ga/make-addon)]
    (proto/initialize! a {:sources [(source/make-inline-source :source/test test-rules)]})
    (is (some? (ga/guard)))
    (is (some? (registry/projection :mcp)))
    (proto/shutdown! a)
    (is (nil? (ga/guard)))
    (is (nil? (registry/projection :mcp))
        "a shut-down addon must not leave its projection routing to a dead guard")))

(deftest initialize-is-idempotent
  (let [a (ga/make-addon)]
    (try
      (proto/initialize! a {:sources [(source/make-inline-source :source/test test-rules)]})
      (let [again (proto/initialize! a nil)]
        (is (:already-initialized? again))
        (is (= 2 (ga/rule-count))
            "a second initialize must not rebuild the guard from a different config"))
      (finally (proto/shutdown! a)))))

(deftest the-addon-declares-its-identity-and-seam
  (let [a (ga/make-addon)]
    (is (= "hive.guard" (proto/addon-id a)))
    (is (= :native (proto/addon-type a)))
    (let [tools (proto/tools a)
          guard (first tools)]
      (is (= ["guard"] (mapv :name tools))
          "exactly one tool: the `guard` seam over MCP")
      (is (= ["decide" "status" "waiver" "permission" "permissions" "revoke-permission"]
             (get-in guard [:inputSchema :properties "command" :enum])))
      (is (ifn? (:handler guard)))
      (is (contains? (proto/capabilities a) :tools)
          "an addon that declares tools must advertise the capability"))
    (is (contains? (proto/hooks a) :guard/decide)
        "the seam is published through the host ext registry")
    (let [seam (:guard/decide (proto/hooks a))]
      (is (ifn? seam) "the seam is callable")
      (is (var? seam)
          "published as the VAR, so a reload of this namespace reaches a host that already captured it")
      (is (identical? #'ga/decide seam)))))

;;; ===========================================================================
;;; Arming — a source cold at init must not disarm the guard for the process
;;; ===========================================================================

(defn- cold-then-warm-source
  "An IGuardRuleSource UNAVAILABLE for its first `cold-loads` loads, answering
   with `rules` after that. Every load is counted in the `calls` atom."
  [calls cold-loads rules]
  (reify gp/IGuardRuleSource
    (source-id [_] :source/cold-then-warm)
    (load-rules [_]
      (if (< (swap! calls inc) (inc cold-loads))
        (throw (ex-info "guard: memory rule source is unavailable"
                        {:error :guard/source-unavailable}))
        (vec rules)))))

(deftest a-guard-built-while-its-source-was-cold-arms-at-the-seam
  (let [calls (atom 0)]
    (with-booted* [(cold-then-warm-source calls 1 test-rules)] :enforce
      (fn [_]
        (is (zero? (ga/rule-count))
            "the source was unavailable at init, so the guard boots holding nothing")
        (is (false? (:armed? (ga/status))))
        (let [d (ga/decide :mcp (sed-call))]
          (is (= 2 (ga/rule-count))
              "the seam reloads a guard that holds no rules")
          (is (ga/denied? d)
              "and the call that armed it is judged by the rules it just loaded"))))))

(deftest re-arming-is-cooldown-gated
  (let [calls (atom 0)]
    (with-booted* [(cold-then-warm-source calls 1000 test-rules)] :enforce
      (fn [_]
        (is (= 1 @calls) "init loads once")
        (dotimes [_ 5] (ga/decide :mcp (sed-call)))
        (is (= 2 @calls)
            "a source that stays cold is retried once per cooldown, not once per call")
        (is (= 1 (:attempts (:rearm (ga/status))))
            "and the attempt is visible, so 'still cold' is distinguishable from 'never tried'")))))

(deftest an-armed-guard-does-not-reload-at-the-seam
  (let [calls (atom 0)]
    (with-booted* [(cold-then-warm-source calls 0 test-rules)] :enforce
      (fn [_]
        (is (= 1 @calls))
        (dotimes [_ 5] (ga/decide :mcp (sed-call)))
        (is (= 1 @calls)
            "a guard holding rules must not pay a rule load per tool call")
        (is (zero? (:attempts (:rearm (ga/status)))))))))

(deftest refresh-due?-decides-from-data
  (let [policy {:cooldown-ms 60000 :interval-ms 300000}
        due?   #(ga/refresh-due? (merge policy %))]
    (testing "zero rules"
      (is (true?  (due? {:rule-count 0 :last-ms 0 :refreshed-ms 0 :now 1000}))
          "never attempted: reload at once")
      (is (false? (due? {:rule-count 0 :last-ms 1000 :refreshed-ms 0 :now 30000}))
          "within the cooldown: wait")
      (is (true?  (due? {:rule-count 0 :last-ms 1000 :refreshed-ms 0 :now 70000}))
          "cooldown passed: retry"))
    (testing "an armed guard"
      (is (false? (due? {:rule-count 3 :last-ms 0 :refreshed-ms 1000 :now 200000}))
          "fresh: no reload per tool call")
      (is (true?  (due? {:rule-count 3 :last-ms 0 :refreshed-ms 1000 :now 400000}))
          "stale: older than the interval")
      (is (false? (due? {:rule-count 3 :last-ms 380000 :refreshed-ms 1000 :now 400000}))
          "stale but within the cooldown of the last attempt")
      (is (true?  (due? {:rule-count 3 :last-ms nil :refreshed-ms nil :now 5}))
          "never refreshed counts as stale"))))

(deftest a-rule-added-to-the-source-fires-once-the-interval-passes
  (let [store (atom [(first test-rules)])
        now   (atom 1000)
        src   (reify gp/IGuardRuleSource
                (source-id [_] :source/growable)
                (load-rules [_] (vec @store)))
        a     (ga/make-addon)
        grep  {:tool "Bash" :input {:command "grep -r foo src"}}]
    (try
      (proto/initialize! a {:sources [src] :mode :enforce :ledger-path false
                            :clock #(deref now)
                            :refresh {:cooldown-ms 1000 :interval-ms 10000}})
      (is (= 1 (ga/rule-count)))
      (swap! store conj (second test-rules))
      (swap! now + 5000)
      (ga/decide :mcp grep)
      (is (= 1 (ga/rule-count)) "within the interval the rule set is kept")
      (swap! now + 6000)
      (let [d (ga/decide :mcp grep)]
        (is (= 2 (ga/rule-count)) "past the interval the seam re-reads its sources")
        (is (= :warn (:guard/verdict d))
            "and the rule written since fires on that very call, with no refresh!"))
      (finally (proto/shutdown! a)))))

;;; ===========================================================================
;;; Reload — a re-initialized guard (git live remount) must not come back empty
;;; ===========================================================================

(defn- flaky-source
  "A source answering `rules` while `up?` holds and throwing (a source that
   timed out) while it does not. Loads are counted in `calls`."
  [calls up? rules]
  (reify gp/IGuardRuleSource
    (source-id [_] :source/flaky)
    (load-rules [_]
      (swap! calls inc)
      (if @up?
        (vec rules)
        (throw (ex-info "guard: memory rule source timed out"
                        {:error :guard/source-unavailable}))))))

(defn- boot!
  "Initialize a fresh addon over `src`, :enforce, driven by the `now` clock."
  [src now]
  (let [a (ga/make-addon)]
    (proto/initialize! a {:sources [src] :mode :enforce :ledger-path false
                          :clock #(deref now)
                          :refresh {:cooldown-ms 60000 :backoff-base-ms 2000
                                    :interval-ms 300000}})
    a))

(deftest retry-wait-backs-off-to-the-cooldown
  (let [w #(ga/retry-wait-ms {:cooldown-ms 60000 :backoff-base-ms 2000 :failures %})]
    (is (= [60000 2000 4000 8000 16000 32000 60000 60000] (mapv w [0 1 2 3 4 5 6 50])))
    (is (= 60000 (ga/retry-wait-ms {:cooldown-ms 60000 :failures 3}))
        "no backoff-base: the plain cooldown")))

(deftest an-arming-guard-retries-with-backoff-until-armed
  (let [calls (atom 0) up? (atom false) now (atom 1000)
        a (boot! (flaky-source calls up? test-rules) now)
        attempts #(:attempts (:rearm (ga/status)))]
    (try
      (is (zero? (ga/rule-count)))
      (ga/decide :mcp (sed-call))
      (is (= 1 (attempts)) "first retry at once")
      (swap! now + 1500)
      (ga/decide :mcp (sed-call))
      (is (= 1 (attempts)) "inside the 2s backoff: no attempt")
      (swap! now + 1000)
      (ga/decide :mcp (sed-call))
      (is (= 2 (attempts)) "2.5s later: second attempt")
      (swap! now + 3000)
      (ga/decide :mcp (sed-call))
      (is (= 2 (attempts)) "the wait doubled to 4s: 3s is too soon")
      (swap! now + 1500)
      (reset! up? true)
      (let [d (ga/decide :mcp (sed-call))]
        (is (= 3 (attempts)) "retried again, not stopped after one attempt")
        (is (= 2 (ga/rule-count)) "and armed the moment the source answered")
        (is (ga/denied? d))
        (is (zero? (:failures (:rearm (ga/status)))) "success resets the backoff"))
      (finally (proto/shutdown! a)))))

(deftest a-reinit-over-a-failing-source-keeps-the-previous-rules-armed
  (let [calls (atom 0) up? (atom true) now (atom 1000)
        src (flaky-source calls up? test-rules)
        a1  (boot! src now)]
    (is (= 2 (ga/rule-count)))
    (proto/shutdown! a1)
    (is (nil? (ga/guard)))
    ;; the remount: the memory source times out while the new guard is built
    (reset! up? false)
    (let [a2 (boot! src now)]
      (try
        (is (= 2 (ga/rule-count)) "the new guard starts from the previous snapshot")
        (is (true? (:armed? (ga/status))))
        (is (nil? (:disarmed-since (:rearm (ga/status)))))
        (is (zero? (:refreshed-ms (:rearm (ga/status))))
            "carried rules are not a read: the seam keeps trying")
        (is (ga/denied? (ga/decide :mcp (sed-call)))
            "and the deny rule fires in :enforce, with the source still down")
        (is (= 2 (ga/rule-count)) "a failed re-read keeps them")
        (is (pos? (:failures (:rearm (ga/status)))) "the failed re-read backs off")
        (reset! up? true)
        (swap! now + 5000)
        (ga/decide :mcp (sed-call))
        (is (pos? (:refreshed-ms (:rearm (ga/status)))) "once the source answers it is re-read")
        (finally (proto/shutdown! a2))))))

(deftest a-snapshot-of-other-sources-is-not-carried-over
  (let [now (atom 1000)
        a1 (boot! (flaky-source (atom 0) (atom true) test-rules) now)]
    (proto/shutdown! a1)
    (let [a2 (ga/make-addon)]
      (try
        (proto/initialize! a2 {:sources [(source/make-inline-source :source/other [])]
                               :mode :enforce :ledger-path false})
        (is (zero? (ga/rule-count)) "rules of another source set are not this guard's rules")
        (is (some? (:disarmed-since (:rearm (ga/status)))))
        (finally (proto/shutdown! a2))))))

(deftest disarmed-in-enforce-is-an-announced-gap-not-an-allow-all
  (let [now (atom 5000)
        a (boot! (flaky-source (atom 0) (atom false) test-rules) now)]
    (try
      (is (zero? (ga/rule-count)))
      (is (= 5000 (:disarmed-since (:rearm (ga/status)))))
      (let [d (ga/evaluate-event {:tool/name "Bash" :guard/phase :pre-tool :guard/harness :mcp
                                  :tool/input {:command "sed -i x f"}})]
        (is (= :disarmed (:guard/gap d)))
        (is (false? (:guard/enforcing? d)) "an allow nobody judged says so")
        (is (pos? (get-in (ga/status) [:gaps :disarmed]))))
      (is (= :degraded (:status (proto/health a))))
      (finally (proto/shutdown! a))))
  (testing "shadow only observes, so an empty guard there is not a gap"
    (with-booted* [(source/make-inline-source :source/empty [])] :shadow
      (fn [_]
        (is (nil? (:guard/gap (ga/evaluate-event {:tool/name "Bash" :guard/phase :pre-tool :guard/harness :mcp})))))))
  (testing "a guard that holds rules is untouched"
    (with-guard
      (fn [_]
        (is (nil? (:disarmed-since (:rearm (ga/status)))))
        (is (nil? (:guard/gap (ga/evaluate-event {:tool/name "Bash" :guard/phase :pre-tool :guard/harness :mcp}))))))))

;;; ===========================================================================
;;; Adoption — a vendor publishes a projection; mount ORDER must not decide
;;; whether its calls are judged
;;; ===========================================================================

(defn- stub-projection
  "An IGuardProjection for `harness`. Decodes through the :mcp projection so the
   event it yields is conformant, restamps the harness, and marks what it
   encoded — so a test can tell WHICH projection answered."
  [harness]
  (let [inner (mcp/make-projection)]
    (reify gp/IGuardProjection
      (harness-id [_] harness)
      (decode-event [_ raw] (some-> (gp/decode-event inner raw)
                                    (assoc :guard/harness harness)))
      (encode-decision [_ d] (assoc d :encoded-by harness))
      (render-config [_ _] {:files [] :notes []}))))

(defn- with-booted-ports*
  "Boot a GuardAddon whose host offers extension ports backed by `reg`, a map
   atom standing in for the host's extension registry. DIP: the guard is given
   the two functions it needs, never the host's registry namespace.

   `:ledger-path false` for the same reason as `with-booted*`."
  [reg sources mode f]
  (let [a (ga/make-addon)]
    (try
      (proto/initialize! a {:sources sources
                            :mode mode
                            :ledger-path false
                            :runtime/ports {:extension/keys (fn [] (set (keys @reg)))
                                            :extension/get  (fn [k] (get @reg k))}})
      (f a)
      (finally (proto/shutdown! a)))))

(deftest a-projection-published-before-the-guard-mounted-is-adopted-at-init
  (let [reg (atom {(gp/projection-ext-key :test-vendor) (stub-projection :test-vendor)})]
    (with-booted-ports* reg [(source/make-inline-source :source/test test-rules)] :enforce
      (fn [_]
        (is (contains? (set (registry/harnesses)) :test-vendor)
            "a vendor that mounted first is picked up when the guard boots")
        (is (= [:test-vendor] (:harnesses (:adopted (ga/status)))))
        (let [d (ga/decide :test-vendor (sed-call))]
          (is (ga/denied? d)
              "an adopted harness routes to the SAME evaluator and the same rules")
          (is (= :test-vendor (:encoded-by d))
              "and is encoded by the vendor's own projection, not by :mcp"))))))

(deftest a-projection-published-after-the-guard-mounted-is-adopted-at-the-seam
  (testing "THE property: mount order cannot decide whether a harness is judged"
    (let [reg (atom {})]
      (with-booted-ports* reg [(source/make-inline-source :source/test test-rules)] :enforce
        (fn [_]
          (is (= :no-projection (:guard/gap (ga/decide :test-vendor (sed-call))))
              "before the vendor mounts its calls are an announced GAP, not an allow")
          (is (false? (:guard/enforcing? (ga/decide :test-vendor (sed-call)))))

          ;; the vendor addon mounts NOW — after the guard already booted
          (swap! reg assoc (gp/projection-ext-key :test-vendor)
                 (stub-projection :test-vendor))

          (let [d (ga/decide :test-vendor (sed-call))]
            (is (ga/denied? d)
                "the very next call is judged — no window, no restart, no re-init")
            (is (= :test-vendor (:encoded-by d)))))))))

(deftest a-projection-published-as-a-var-is-dereferenced
  (testing "a vendor publishes the VAR so a reload of its namespace reaches the
            guard; the guard must adopt what the var HOLDS"
    (let [p   (stub-projection :test-vendor)
          v   (intern *ns* 'published-projection p)
          reg (atom {(gp/projection-ext-key :test-vendor) v})]
      (try
        (with-booted-ports* reg [(source/make-inline-source :source/test test-rules)] :enforce
          (fn [_]
            (is (identical? p (registry/projection :test-vendor))
                "the var was dereferenced, not registered as itself")
            (is (ga/denied? (ga/decide :test-vendor (sed-call))))))
        (finally (ns-unmap *ns* 'published-projection))))))

(deftest remounting-a-vendor-replaces-its-projection-before-decoding
  (let [key (gp/projection-ext-key :test-vendor)
        a (ga/make-addon)
        projection (fn [label]
                     (let [inner (mcp/make-projection)]
                       (reify gp/IGuardProjection
                         (harness-id [_] :test-vendor)
                         (decode-event [_ raw] (some-> (gp/decode-event inner raw)
                                                       (assoc :guard/harness :test-vendor)))
                         (encode-decision [_ d] (assoc d :encoded-by label))
                         (render-config [_ _] {:files [] :notes []}))))
        first-p (projection :first)
        second-p (projection :second)
        reg (atom {key first-p})]
    (try
      (proto/initialize! a {:sources [(source/make-inline-source :source/test test-rules)]
                            :mode :enforce :ledger-path false
                            :runtime/ports {:extension/keys #(keys @reg)
                                            :extension/get #(get @reg %)}})
      (is (= :first (:encoded-by (ga/decide :test-vendor (sed-call)))))
      (swap! reg assoc key second-p)
      (is (= :second (:encoded-by (ga/decide :test-vendor (sed-call)))))
      (is (identical? second-p (registry/projection :test-vendor)))
      (is (= 2 (:sweeps (:adopted (ga/status)))))
      (finally (proto/shutdown! a)))))

(deftrifecta projection-snapshot-detects-replacements
  hive-knowledge.guard.addon/projection-snapshot-changed?
  {:apply? true
   :golden-path "test/golden/guard/projection-snapshot.edn"
   :cases {:same [{} {}]
           :added [{} {:vendor :a}]
           :removed [{:vendor :a} {}]
           :replaced [{:vendor (String. "projection")} {:vendor (String. "projection")}]
           :stable [{:vendor :a} {:vendor :a}]}
   :gen (clojure.test.check.generators/tuple
         (clojure.test.check.generators/return {:vendor :a})
         (clojure.test.check.generators/elements [{:vendor :a} {:vendor :b} {}]))
   :pred boolean?
   :num-tests 30
   :mutations [["keys-only" (fn [previous current]
                               (not= (set (keys previous)) (set (keys current))))]
               ["always-changed" (fn [_ _] true)]]})

(deftest a-published-value-that-is-not-a-projection-is-skipped-not-registered
  (testing "a registry entry that cannot decode is WORSE than an absent one —
            it would stop `decide` reporting the gap"
    (doseq [junk ["projection" {:harness-id :test-vendor} 42 (fn [_] :deny)]]
      (let [reg (atom {(gp/projection-ext-key :test-vendor) junk})]
        (with-booted-ports* reg [(source/make-inline-source :source/test test-rules)] :enforce
          (fn [_]
            (is (nil? (registry/projection :test-vendor))
                (str "registered junk: " (pr-str junk)))
            (is (= :no-projection (:guard/gap (ga/decide :test-vendor (sed-call))))
                "the harness stays an announced gap")))))))

(deftest only-the-projection-key-namespace-is-swept
  (testing "the guard shares the host registry with every other addon, so the
            sweep must not adopt keys that are not projections"
    (let [reg (atom {:guard/decide            (fn [_ _] :never-a-projection)
                     :multi/some-op           (stub-projection :wrong-a)
                     :saa/some-strategy       (stub-projection :wrong-b)
                     :guard-projection/vendor (stub-projection :vendor)})]
      (with-booted-ports* reg [(source/make-inline-source :source/test test-rules)] :enforce
        (fn [_]
          (is (= #{:mcp :vendor} (set (registry/harnesses)))
              "only the guard-projection namespace was read")
          (is (= [:vendor] (:harnesses (:adopted (ga/status))))))))))

(deftest an-unchanged-registry-is-not-re-swept
  (testing "the miss path must not pay a resolve per call — the sweep is gated
            on the KEY SET, so a stable registry costs one comparison;
            replacement detection now also resolves published identities on
            each call, but a stable identity still avoids re-registration"
    (let [reads (atom 0)
          reg   (atom {})
          a     (ga/make-addon)]
      (try
        (proto/initialize! a {:sources [(source/make-inline-source :source/test test-rules)]
                              :mode :enforce
                              :runtime/ports {:extension/keys (fn [] (set (keys @reg)))
                                              :extension/get  (fn [k]
                                                                (swap! reads inc)
                                                                (get @reg k))}})
        (swap! reg assoc (gp/projection-ext-key :test-vendor)
               (stub-projection :test-vendor))
        (dotimes [_ 5] (ga/decide :test-vendor (sed-call)))
        (is (= 5 @reads)
            "one resolve per call for the one key that appeared, not one registration per call")
        (is (= 1 (:sweeps (:adopted (ga/status))))
            "and one sweep, because the key set and resolved identity stopped changing")

        (testing "a harness nobody ever publishes never resolves anything extra"
          (dotimes [_ 5] (ga/decide :absent-vendor (sed-call)))
          (is (= 10 @reads))
          (is (= 1 (:sweeps (:adopted (ga/status))))))
        (finally (proto/shutdown! a))))))

(deftest a-host-that-cannot-enumerate-its-registry-still-boots-and-judges
  (testing "adoption is an ENRICHMENT — a host with no :extension/keys port
            degrades to the projections the addon registers itself, it does not
            fail to arm"
    (doseq [[label ports] [["no ports at all" nil]
                           ["ports without the sweep" {:extension/get (fn [_] nil)}]
                           ["a port that throws" {:extension/keys (fn [] (throw (ex-info "boom" {})))
                                                  :extension/get  (fn [_] nil)}]]]
      (let [a (ga/make-addon)]
        (try
          (let [res (proto/initialize! a {:sources [(source/make-inline-source :source/test test-rules)]
                                          :mode :enforce
                                          :runtime/ports ports})]
            (is (:success? res) label)
            (is (ga/denied? (ga/decide :mcp (sed-call)))
                (str label " — :mcp still judges"))
            (is (= [] (:harnesses (:adopted (ga/status)))) label))
          (finally (proto/shutdown! a)))))))

(deftest the-status-says-whether-a-sweep-could-run-at-all
  (testing "`:sweeps 0` alone cannot tell an unpublished registry from a guard
            that never received its ports — the ambiguity that hid a guard
            running unfed against a live coordinator"
    (let [reg (atom {(gp/projection-ext-key :test-vendor) (stub-projection :test-vendor)})]
      (with-booted-ports* reg [(source/make-inline-source :source/test test-rules)] :enforce
        (fn [_]
          (let [{:keys [ports? sweeps]} (:adopted (ga/status))]
            (is (true? ports?) "the host injected the ports")
            (is (= 1 sweeps) "and a sweep actually ran")))))

    (let [a (ga/make-addon)]
      (try
        (proto/initialize! a {:sources [(source/make-inline-source :source/test test-rules)]
                              :mode :enforce})
        (let [{:keys [ports? sweeps]} (:adopted (ga/status))]
          (is (false? ports?)
              "no :runtime/ports reached the addon, so no sweep was possible")
          (is (zero? sweeps)
              "the same 0 as an empty registry — :ports? is what separates them"))
        (finally (proto/shutdown! a))))))

(deftest shutdown-drops-adopted-projections-too
  (testing "an adopted projection outliving the guard would answer `decide` for
            a harness whose evaluator is gone"
    (let [reg (atom {(gp/projection-ext-key :test-vendor) (stub-projection :test-vendor)})
          a   (ga/make-addon)]
      (proto/initialize! a {:sources [(source/make-inline-source :source/test test-rules)]
                            :mode :enforce
                            :runtime/ports {:extension/keys (fn [] (set (keys @reg)))
                                            :extension/get  (fn [k] (get @reg k))}})
      (is (= #{:mcp :test-vendor} (set (registry/harnesses))))
      (proto/shutdown! a)
      (is (nil? (registry/projection :test-vendor)))
      (is (nil? (registry/projection :mcp)))
      (is (= [] (:harnesses (:adopted (ga/status))))
          "and the sweep state is cleared, so a re-init re-adopts rather than
           trusting a set swept for a dead guard"))))
