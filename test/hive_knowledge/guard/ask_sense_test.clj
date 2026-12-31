;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.ask-sense-test
  "A native ask (Claude Code's own permission dialog) is announced as ONE
   sixth-sense `ask` sense through the `:on-native-ask` port, so a pane that
   waits on the guard is visible outside the pane (friction
   20261120011711-62213476). Every emitter here is a recording or throwing
   stub handed in through the opts: no with-redefs, no host."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.protocol :as proto]
            [hive-guard.core.registry :as registry]
            [hive-guard.core.source :as source]
            [hive-knowledge.guard.addon :as ga]
            [hive-knowledge.guard.ask :as ask]
            [hive-knowledge.guard.isolated-ledger :as il]
            [hive-knowledge.host.cloak :as consent]
            [hive-spi.guard.decision :as gd]
            [hive-spi.guard.ports :as gp]))

(use-fixtures :each il/isolated-ledger
  (fn [t] (ask/clear-asks!) (try (t) (finally (ask/clear-asks!)))))

(def ^:private decision
  (gd/ask "this call reaches another project" {:guard/rule-id :guard/session-project-scope}))

(defn- bash-event [sid use-id command]
  {:guard/harness :claude-code :guard/phase :pre-tool :session/id sid
   :cwd "/home/op/PP/hive" :tool/name "Bash" :tool/input {"command" command}
   :tool/use-id use-id})

(def ^:private mcp-event
  {:guard/harness :claude-code :guard/phase :pre-tool :session/id "s-mcp"
   :agent/id "coordinator-a" :tool/name "mcp__hive__memory" :tool/use-id "toolu_m"
   :tool/input {"command" "query" "scope" "baston" "content" "TOKEN=sk-live-secret"}})

(defn- recording []
  (let [seen (atom [])]
    [seen (fn [sense] (swap! seen conj sense) :recorded)]))

(defn- opts [port now]
  (cond-> {:consent (consent/deny-consent) :now now
           :projects-of (fn [_ _] #{"baston"})}
    port (assoc :on-native-ask port)))

(deftest a-native-ask-emits-one-ask-sense
  (let [[seen port] (recording)
        d (ask/resolve-ask decision mcp-event (opts port 0))]
    (is (= :ask (:guard/verdict d)))
    (is (= 1 (count @seen)) "one sense for one native ask")
    (let [s (first @seen)]
      (is (= :ask (:event-type s)) "the existing sixth-sense ask class perceives :ask")
      (is (= "coordinator-a" (:agent-id s)))
      (is (= "s-mcp" (get-in s [:data :session])))
      (is (= "coordinator-a" (get-in s [:data :agent])))
      (is (= "guard/session-project-scope" (get-in s [:data :rule-id])))
      (is (= ["baston"] (get-in s [:data :projects])))
      (is (= "memory" (get-in s [:data :tool])))
      (is (= "query" (get-in s [:data :command])))
      (is (= "claude-code" (get-in s [:data :harness])))
      (is (= "toolu_m" (get-in s [:data :tool-use-id])))
      (is (= "this call reaches another project" (get-in s [:data :reason])))
      (is (string? (:message s)))
      (is (not (str/includes? (:message s) "\n")) "one line")
      (is (str/includes? (:message s) "guard/session-project-scope"))
      (is (str/includes? (:message s) "baston")))))

(deftest the-sense-carries-no-tool-input
  (let [[seen port] (recording)]
    (ask/resolve-ask decision mcp-event (opts port 0))
    (ask/resolve-ask decision (bash-event "s-b" "toolu_b" "curl -H 'Authorization: Bearer sk-live-secret' x")
                     (opts port 0))
    (is (= 2 (count @seen)))
    (doseq [s @seen]
      (is (not (str/includes? (pr-str s) "sk-live-secret")))
      (is (not (str/includes? (pr-str s) "Authorization"))))
    (testing "a shell command is not a verb: Bash names no command"
      (is (nil? (get-in (second @seen) [:data :command]))))))

(deftest one-ask-one-sense-when-the-hook-is-re-entered
  (let [[seen port] (recording)
        e (bash-event "s-1" "toolu_1" "ls ~/PP/baston")]
    (dotimes [i 3] (ask/resolve-ask decision e (opts port i)))
    (is (= 1 (count @seen)) "the same [session tool-use-id] is one ask")
    (ask/resolve-ask decision (bash-event "s-1" "toolu_2" "ls ~/PP/baston") (opts port 5))
    (is (= 2 (count @seen)) "a new call is a new ask")
    (ask/resolve-ask decision (bash-event "s-2" "toolu_1" "ls ~/PP/baston") (opts port 6))
    (is (= 3 (count @seen)) "another session's call is its own ask")
    (testing "with no tool-use id the call's fingerprint in its session is the identity"
      (let [e2 (dissoc (bash-event "s-3" nil "ls ~/PP/baston") :tool/use-id)]
        (ask/resolve-ask decision e2 (opts port 7))
        (ask/resolve-ask decision e2 (opts port 8))
        (is (= 4 (count @seen)))))
    (testing "after the window the same identity asks again"
      (ask/resolve-ask decision e (opts port (inc ask/default-pending-ttl-ms)))
      (is (= 5 (count @seen))))))

(deftest a-throwing-emitter-changes-nothing
  (let [e (bash-event "s-t" "toolu_t" "ls ~/PP/baston")
        plain (ask/resolve-ask decision e (opts nil 0))
        pending (ask/pending-asks)
        calls (atom 0)
        boom (fn [_] (swap! calls inc) (throw (ex-info "emitter down" {})))
        fatal (fn [_] (swap! calls inc) (throw (AssertionError. "worse")))
        _ (ask/clear-asks!)
        d1 (ask/resolve-ask decision e (opts boom 0))
        _ (ask/clear-asks!)
        d2 (ask/resolve-ask decision e (opts fatal 0))]
    (is (= 2 @calls) "the emitter was reached both times")
    (is (= plain d1 d2) "the verdict is exactly the one with no emitter")
    (is (= pending (ask/pending-asks)) "the pending prompt is recorded as before")))

(deftest only-a-native-prompt-is-sensed
  (let [[seen port] (recording)]
    (testing "a non-native harness goes through consent, not the pane"
      (ask/resolve-ask decision (assoc mcp-event :guard/harness :mcp) (opts port 0)))
    (testing "a Stop cannot prompt"
      (ask/resolve-ask decision {:guard/harness :claude-code :guard/phase :stop :session/id "s"}
                       (opts port 0)))
    (testing "other verdicts"
      (doseq [d [(gd/allow) (gd/warn "w") (gd/deny "d")]]
        (ask/resolve-ask d mcp-event (opts port 0))))
    (is (empty? @seen))))

(deftest the-shout-emitter-is-total-and-shouts-the-ask-class
  (let [shouts (atom [])
        ok   (ask/shout-emitter (fn [a t d] (swap! shouts conj [a t d]) true))
        bad  (ask/shout-emitter (fn [_ _ _] (throw (ex-info "host down" {}))))
        s    (ask/ask-sense decision mcp-event #{"baston"})]
    (is (true? (deref (ok s) 2000 ::timeout)))
    (is (= [["coordinator-a" :ask (assoc (:data s) :message (:message s))]] @shouts))
    (is (nil? (deref (bad s) 2000 ::timeout)) "a throwing host is swallowed")))

;;; ---------------------------------------------------------------------------
;;; Through the seam: `decide` reaches the port the addon was configured with
;;; ---------------------------------------------------------------------------

(def ^:private native-projection
  ;; A stand-in Claude Code projection: the payload IS the GuardEvent, the
  ;; decision is handed back as is.
  (reify gp/IGuardProjection
    (harness-id [_] :claude-code)
    (decode-event [_ raw] raw)
    (encode-decision [_ d] d)
    (render-config [_ _] nil)))

(def ^:private ask-rule
  {:rule/id :test/ask-bash :rule/phases #{:pre-tool}
   :rule/match {:match/tool ["Bash"]}
   :rule/verdict :ask :rule/reason "bash needs the operator"})

(defn- with-native-addon [port f]
  (let [a (ga/make-addon)
        snapshot (mapv registry/projection (registry/harnesses))]
    (try
      (is (:success? (proto/initialize!
                      a {:mode :enforce :ledger-path false
                         :sources [(source/make-inline-source :test/ask [ask-rule])]
                         ;; nil port = explicitly none, never the host default
                         :ask {:consent (consent/deny-consent) :on-native-ask port}})))
      (registry/register! native-projection)
      (f)
      (finally
        (proto/shutdown! a)
        (registry/clear!)
        (run! registry/register! snapshot)))))

(deftest decide-announces-a-native-ask-through-the-configured-port
  (let [[seen port] (recording)
        e (bash-event "s-seam" "toolu_seam" "ls")]
    (with-native-addon port
      (fn []
        (is (= :ask (:guard/verdict (ga/decide :claude-code e))))
        (is (= :ask (:guard/verdict (ga/decide :claude-code e))) "the hook re-entered")))
    (is (= 1 (count @seen)))
    (is (= "test/ask-bash" (get-in (first @seen) [:data :rule-id])))
    (is (= "Bash" (get-in (first @seen) [:data :tool])))))

(deftest decide-answers-the-same-when-the-port-throws
  (let [e (bash-event "s-thr" "toolu_thr" "ls")
        plain (atom nil)
        thrown (atom nil)]
    (with-native-addon nil (fn [] (reset! plain (ga/decide :claude-code e))))
    (ask/clear-asks!)
    (with-native-addon (fn [_] (throw (ex-info "emitter down" {})))
      (fn [] (reset! thrown (ga/decide :claude-code e))))
    (is (= :ask (:guard/verdict @thrown)))
    (is (= @plain @thrown))))

;;; ---------------------------------------------------------------------------
;;; Fix round 1 (review 20261204184420-2ee4d51f)
;;; ---------------------------------------------------------------------------

(deftest a-hung-shout-holds-one-thread-and-never-slows-the-hook
  (let [latch     (java.util.concurrent.CountDownLatch. 1)
        in-flight (atom 0)
        peak      (atom 0)
        calls     (atom 0)
        hung      (fn [_ _ _]
                    (swap! calls inc)
                    (swap! peak max (swap! in-flight inc))
                    (try (.await latch 30 java.util.concurrent.TimeUnit/SECONDS)
                         (finally (swap! in-flight dec))))
        port      (ask/shout-emitter hung)
        t0        (System/nanoTime)
        verdicts  (mapv (fn [i]
                          (:guard/verdict
                           (ask/resolve-ask decision (bash-event "s-hung" (str "toolu_" i) "ls ~/PP/baston")
                                            (opts port i))))
                        (range 1000))
        ms        (/ (- (System/nanoTime) t0) 1e6)
        _         (Thread/sleep 50)
        peak-seen @peak]
    (.countDown latch)
    (is (= (repeat 1000 :ask) verdicts))
    (is (< ms 2000.0) (str "1000 asks took " ms " ms"))
    (is (<= peak-seen 1) (str "shout-fn calls in flight at once: " peak-seen))
    (is (<= @calls (+ 1 ask/sense-queue-capacity)) "past the queue the senses are dropped")))

(deftest a-third-party-mcp-command-never-reaches-the-sense
  (let [sense (fn [tool input]
                (ask/ask-sense decision
                               {:guard/harness :claude-code :guard/phase :pre-tool :session/id "s-x"
                                :tool/name tool :tool/input input}
                               #{"baston"}))]
    (doseq [[tool input secret] [["mcp__ssh__exec" {"command" "printenv aws_secret_access_key"}
                                  "aws_secret_access_key"]
                                 ["mcp__vault__put" {"command" "sk-live-abc123def456"}
                                  "sk-live-abc123def456"]
                                 ["mcp__shell__run" {"command" "echo hunter2"} "hunter2"]
                                 ["mcp__hive__memory" {"command" "sk-live-abc123def456"}
                                  "sk-live-abc123def456"]]]
      (let [s (sense tool input)]
        (is (nil? (get-in s [:data :command])) tool)
        (is (not (str/includes? (pr-str s) secret)) tool)
        (is (not (str/includes? (pr-str s) (get input "command"))) tool)))
    (testing "a hive tool's dispatch verb is still carried"
      (doseq [[tool verb] [["mcp__hive__memory" "query"] ["mcp__hive__carto" "carto search"]
                           ["mcp__hive__kanban" "plan-to-kanban"] ["mcp__hive__memory" "batch-add"]]]
        (is (= verb (get-in (sense tool {"command" verb}) [:data :command])) tool)))))

(deftest a-free-text-hive-command-never-reaches-the-sense
  ;; Review 20261204190137-34b54193: a hive tool whose `command` is free text
  ;; (bash's shell line, clojure_eval's code) passes the mcp__hive__ gate.
  ;; Each command below fits the verb regex, so only the exclusion stops it.
  (let [sense (fn [tool input]
                (ask/ask-sense decision
                               {:guard/harness :claude-code :guard/phase :pre-tool :session/id "s-ft"
                                :tool/name tool :tool/input input}
                               #{"baston"}))]
    (doseq [[tool command secret] [["mcp__hive__bash" "export token abc" "token abc"]
                                   ["mcp__hive__bash" "hunter" "hunter"]
                                   ["mcp__hive__bash" "printenv secret" "printenv secret"]
                                   ["mcp__hive__clojure_eval" "secret passphrase" "passphrase"]]]
      (let [s (sense tool {"command" command})]
        (is (nil? (get-in s [:data :command])) [tool command])
        (is (not (str/includes? (pr-str s) command)) [tool command])
        (is (not (str/includes? (pr-str s) secret)) [tool command])))
    (testing "a hive dispatch verb still comes through"
      (doseq [[tool verb] [["mcp__hive__memory" "query"] ["mcp__hive__carto" "carto search"]]]
        (let [s (sense tool {"command" verb})]
          (is (= verb (get-in s [:data :command])) tool)
          (is (str/includes? (:message s) verb) tool))))))

(deftest the-dedup-memory-is-capped
  (let [[seen port] (recording)]
    (dotimes [i 50]
      (ask/resolve-ask decision (bash-event "s-cap" (str "toolu_" i) "ls ~/PP/baston")
                       (assoc (opts port i) :announce-cap 16)))
    (is (= 50 (count @seen)) "every distinct ask is still announced")
    (is (<= (ask/announced-count) 16))
    (testing "the newest identity is kept, so its re-entry stays one sense"
      (ask/resolve-ask decision (bash-event "s-cap" "toolu_49" "ls ~/PP/baston")
                       (assoc (opts port 60) :announce-cap 16))
      (is (= 50 (count @seen))))))
