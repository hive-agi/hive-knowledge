(ns hive-knowledge.guard.ask-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-dsl.result :as r]
            [hive-knowledge.guard.ask :as ask]
            [hive-knowledge.host.cloak :as consent]
            [hive-spi.guard.decision :as gd]
            [malli.core :as m]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-knowledge.guard.consent-stub :as stub]))

(use-fixtures :each (fn [t] (ask/clear-asks!) (t) (ask/clear-asks!)))

(defn- stub-consent
  "Asker answering `answer` (:granted, :denied or :throw), recording requests in `asked`."
  [answer asked]
  (stub/asker :stub (fn [request]
     (swap! asked conj request)
     (case answer
       :granted (r/ok :granted)
       :denied  (r/err :seal/denied {:message "declined"})
       :throw   (throw (ex-info "boom" {}))))))

(def ^:private claude-event
  {:guard/harness :claude-code :guard/phase :pre-tool
   :tool/name "mcp__hive__memory"
   :tool/input {"command" "query" "scope" "baston"}})

(def ^:private floor-event
  {:guard/harness :mcp :guard/phase :pre-tool
   :tool/name "memory"
   :tool/input {:command "query" :scope "baston" :_caller_id "c-1"
                :_caller_cwd "hive" :agent_id "coordinator"}})

(def ^:private asked-decision
  (gd/ask "this call reaches another project" {:guard/rule-id :guard/session-project-scope}))

(defn- opts [consent now] {:consent consent :now now})

(deftest tool-key-drops-the-mcp-server-prefix
  (is (= "memory" (ask/tool-key "mcp__hive__memory")))
  (is (= "x" (ask/tool-key "mcp__claude_ai_Gmail__x")))
  (is (= "Bash" (ask/tool-key "Bash")))
  (is (nil? (ask/tool-key nil))))

(deftest one-call-has-one-fingerprint-across-harnesses
  (is (= (ask/fingerprint claude-event) (ask/fingerprint floor-event)))
  (is (not= (ask/fingerprint claude-event)
            (ask/fingerprint (assoc-in claude-event [:tool/input "scope"] "hive")))))

(deftrifecta fingerprint-contract
  hive-knowledge.guard.ask/fingerprint
  {:golden-path "test/golden/guard/ask-fingerprint.edn"
   :apply?      true
   :cases       {:claude [claude-event]
                 :floor  [floor-event]
                 :empty  [{}]
                 :no-input [{:tool/name "Bash"}]}
   :gen         (gen/fmap vector
                          (gen/fmap (fn [[t i]] {:tool/name t :tool/input i})
                                    (gen/tuple (gen/elements ["Bash" "mcp__hive__memory" "x"])
                                               (gen/map (gen/elements [:command "command" :_caller_id "agent_id"])
                                                        gen/string-alphanumeric))))
   :pred        (fn [fp] (and (string? fp) (= 12 (count fp))))
   :num-tests   200
   ;; transport-stamped keys must not change the digest: the mutations that
   ;; keep them in, or key on the raw name, are the contract.
   :mutations   [["keeps-transport-keys" (fn [e] (hive-knowledge.guard.ask/fingerprint (update e :tool/input merge {:_x 1 "agent_id" "a"})))]
                 ["raw-tool-name" (fn [e] (str (:tool/name e) (:tool/input e)))]]})

(deftest every-other-verdict-passes-through
  (doseq [d [(gd/allow) (gd/warn "w") (gd/deny "d")]]
    (is (= d (ask/resolve-ask d floor-event (opts nil 0))))))

(deftest a-native-asker-gets-the-ask-back
  (let [asked (atom [])
        d     (ask/resolve-ask asked-decision claude-event (opts (stub-consent :granted asked) 0))]
    (is (= :ask (:guard/verdict d)))
    (is (= (:guard/rule-id asked-decision) (:guard/rule-id d)))
    (is (str/starts-with? (:guard/reason d) (:guard/reason asked-decision)))
    (is (empty? @asked))))

(deftest the-floor-asks-a-call-the-harness-prompted-for
  ;; The record of a native prompt is no proof a person answered (review
  ;; 20261204195452-7e756fa9): the floor arrival is asked like any other.
  (let [asked (atom [])
        c     (stub-consent :denied asked)]
    (ask/resolve-ask asked-decision claude-event (opts c 1000))
    (testing "the first arrival is asked, not allowed by the prompt"
      (let [d (ask/resolve-ask asked-decision floor-event (opts c 2000))]
        (is (= :deny (:guard/verdict d)))
        (is (nil? (:guard/granted d)))
        (is (gd/valid? d))
        (is (= 1 (count @asked)))))
    (testing "a second arrival is asked again"
      (is (= :deny (:guard/verdict (ask/resolve-ask asked-decision floor-event (opts c 3000)))))
      (is (= 2 (count @asked))))))

(deftest a-prompt-expires
  (let [asked (atom [])]
    (ask/resolve-ask asked-decision claude-event {:consent nil :now 0 :ttl-ms 10})
    (is (= :deny (:guard/verdict (ask/resolve-ask asked-decision floor-event
                                                  (opts (stub-consent :denied asked) 11)))))))

(deftest consent-decides-everything-else
  (testing "an explicit yes runs the call"
    (let [d (ask/resolve-ask asked-decision floor-event (opts (stub-consent :granted (atom [])) 0))]
      (is (= :allow (:guard/verdict d)))
      (is (= :stub (:guard/granted d)))
      (is (gd/valid? d))))
  (doseq [answer [:denied :throw]]
    (testing (str "anything short of yes refuses: " answer)
      (let [d (ask/resolve-ask asked-decision floor-event (opts (stub-consent answer (atom [])) 0))]
        (is (= :deny (:guard/verdict d)))
        (is (gd/valid? d))
        (is (str/includes? (:guard/reason d) "this call reaches another project"))
        (is (str/includes? (:guard/reason d) "did not allow")))))
  (testing "no channel refuses"
    (is (= :deny (:guard/verdict (ask/resolve-ask asked-decision floor-event (opts nil 0)))))))

(deftest the-consent-request-is-a-guard-ask
  (let [req (ask/consent-request asked-decision floor-event)]
    (is (= :guard-ask (:kind req)))
    (is (str/includes? (:tool req) "memory"))
    (is (str/includes? (:rule-id req) "guard/session-project-scope"))
    (is (str/includes? (:reason req) "another project")))
  (testing "a moment with no tool still asks"
    (let [req (ask/consent-request asked-decision {:guard/harness :mcp :guard/phase :stop})]
      (is (= "stop" (:tool req))))))

(deftest a-native-prompt-says-what-a-yes-grants
  (let [o  (assoc (opts (consent/deny-consent) 0)
                  :projects-of (fn [_ _] #{"baston"}))
        on (fn [tool] (assoc claude-event :tool/name tool :session/id "s-1"
                             :tool/input {"command" "ls ~/PP/baston"}))]
    (testing "a yes to a non-MCP tool is invisible to the guard: one call only"
      (doseq [tool ["Bash" "Read" "Edit" "Grep" "mcp__other__x"]]
        (let [d (ask/resolve-ask asked-decision (on tool) o)]
          (is (= :ask (:guard/verdict d)) tool)
          (is (str/starts-with? (:guard/reason d) (:guard/reason asked-decision)) tool)
          (is (str/includes? (:guard/reason d) "this one call only") tool)
          (is (str/includes? (:guard/reason d) "hive MCP") tool)
          (is (str/includes? (:guard/reason d) ":match/allow-projects") tool))))
    (testing "a yes to a hive MCP call is seen at the floor, so it says session"
      (let [d (ask/resolve-ask asked-decision (on "mcp__hive__memory") o)]
        (is (str/includes? (:guard/reason d) "rest of this session"))
        (is (not (str/includes? (:guard/reason d) "this one call only")))))
    (testing "a rule that grants no session is left as it is"
      (let [other (gd/ask "x" {:guard/rule-id :guard/something-else})]
        (is (= other (ask/resolve-ask other (on "Bash") o)))))))

(deftest the-deny-channel-refuses-a-guard-ask
  (let [d (ask/resolve-ask asked-decision floor-event (opts (consent/deny-consent) 0))]
    (is (= :deny (:guard/verdict d)))))

(defn- in-session [event sid input]
  (assoc event :session/id sid :tool/input input))

(defn- projects-of-scope
  "Stub :projects-of: the call's scope is the project it reaches."
  [_decision event]
  (some-> (get-in event [:tool/input "scope"]) vector set))

(deftest a-yes-grants-the-project-for-the-rest-of-the-session
  (testing "a consent channel's yes grants the project to that session"
    (let [asked (atom [])
          o     {:consent (stub-consent :granted asked) :now 0 :projects-of projects-of-scope}
          ev1   (in-session floor-event "s-1" {"command" "query" "scope" "baston"})
          ev2   (in-session floor-event "s-1" {"command" "search" "scope" "baston"})]
      (is (= :stub (:guard/granted (ask/resolve-ask asked-decision ev1 o))))
      (is (= #{["s-1" "baston"]} (ask/session-grants)))
      (testing "a different call into the same project is not asked again"
        (let [d (ask/resolve-ask asked-decision ev2 (assoc o :consent (stub-consent :denied asked)))]
          (is (= :allow (:guard/verdict d)))
          (is (= :session (:guard/granted d)))
          (is (gd/valid? d))
          (is (= 1 (count @asked)))))
      (testing "another session is still asked"
        (is (= :deny (:guard/verdict
                      (ask/resolve-ask asked-decision (assoc ev2 :session/id "s-2")
                                       (assoc o :consent (stub-consent :denied asked)))))))
      (testing "another project is still asked"
        (is (= :deny (:guard/verdict
                      (ask/resolve-ask asked-decision
                                       (in-session floor-event "s-1" {"command" "query" "scope" "other"})
                                       (assoc o :consent (stub-consent :denied asked)))))))))
  (testing "a native asker's yes is seen when the prompted call reaches the floor"
    (ask/clear-asks!)
    (let [o  {:consent (consent/deny-consent) :projects-of projects-of-scope}
          cc (in-session claude-event "s-9" {"command" "query" "scope" "baston"})
          fl (in-session floor-event "s-9" {"command" "query" "scope" "baston"})]
      (is (= :ask (:guard/verdict (ask/resolve-ask asked-decision cc (assoc o :now 0)))))
      (is (empty? (ask/session-grants)) "a prompt alone grants nothing")
      (is (= :deny (:guard/verdict (ask/resolve-ask asked-decision fl (assoc o :now 1))))
          "the prompted call reaching the floor is asked, not allowed (review 20261204195452-7e756fa9)")
      (is (empty? (ask/session-grants))
          "and writes no permission (review 20261204185354-1ce6b7a8 step 1)")
      (testing "the next different Claude Code call in the session is asked again"
        (let [cc2 (in-session claude-event "s-9" {"command" "search" "scope" "baston"})
              d   (ask/resolve-ask asked-decision cc2 (assoc o :now 2))]
          (is (= :ask (:guard/verdict d)))
          (is (nil? (:guard/granted d)))))))
  (testing "only the project-scope rule grants a session"
    (ask/clear-asks!)
    (let [other (gd/ask "x" {:guard/rule-id :guard/something-else})]
      (ask/resolve-ask other (in-session floor-event "s-1" {"command" "query" "scope" "baston"})
                       {:consent (stub-consent :granted (atom [])) :now 0 :projects-of projects-of-scope})
      (is (empty? (ask/session-grants)))))
  (testing "no session id grants nothing"
    (ask/clear-asks!)
    (ask/resolve-ask asked-decision floor-event
                     {:consent (stub-consent :granted (atom [])) :now 0 :projects-of projects-of-scope})
    (is (empty? (ask/session-grants)))))

;;; ---------------------------------------------------------------------------
;;; A native asker's yes on ANY tool: PreToolUse "ask" leaves a pending ask
;;; keyed by [session tool-use-id]; the PostToolUse of that same call (fired
;;; only for a call that ran, so only after a yes) turns it into a session
;;; project permission.
;;; ---------------------------------------------------------------------------

(defn- projects-of-command
  "Stub :projects-of for Bash: the project a `ls <p>` reaches. `all` stands
   for the cross-workspace view, which never yields a grantable project."
  [_decision event]
  (let [c (get-in event [:tool/input "command"] "")]
    (when-let [[_ p] (re-find #"^ls ([^/\s]+)" c)]
      (when-not (= "all" p) #{p}))))

(defn- bash [phase sid use-id cmd]
  (cond-> {:guard/harness :claude-code :guard/phase phase
           :session/id sid :tool/name "Bash"
           :tool/input {"command" cmd}}
    use-id (assoc :tool/use-id use-id)))

(def ^:private bash-opts {:consent (consent/deny-consent) :projects-of projects-of-command})

(deftest a-yes-to-a-bash-prompt-grants-the-project-for-the-session
  (let [pre  (bash :pre-tool "s-b" "toolu_1" "ls baston")
        post (bash :post-tool "s-b" "toolu_1" "ls baston")]
    (let [d (ask/resolve-ask asked-decision pre (assoc bash-opts :now 0))]
      (is (= :ask (:guard/verdict d)))
      (testing "the prompt says the yes is seen, so it grants the session"
        (is (str/includes? (:guard/reason d) "rest of this session"))
        (is (not (str/includes? (:guard/reason d) "this one call only")))))
    (is (empty? (ask/session-grants)) "the prompt alone grants nothing")
    (is (= (gd/allow) (ask/resolve-ask (gd/allow) post (assoc bash-opts :now 5)))
        "the PostToolUse decision itself passes through")
    (is (empty? (ask/session-grants))
        "that the call ran is no evidence a person said yes: no permission (review 20261204185354-1ce6b7a8 step 1)")
    (is (= [] (ask/permissions 5)))
    (is (empty? (ask/pending-asks)) "the pending prompt is spent")
    (testing "the next, different Bash call into the same project is asked again"
      (let [d (ask/resolve-ask asked-decision (bash :pre-tool "s-b" "toolu_2" "ls baston/src")
                               (assoc bash-opts :now 10))]
        (is (= :ask (:guard/verdict d)))
        (is (gd/valid? d))))
    (testing "a Read of the same project is asked too"
      (let [read {:guard/harness :claude-code :guard/phase :pre-tool :session/id "s-b"
                  :tool/name "Read" :tool/input {"file_path" "baston/deps.edn"}
                  :tool/use-id "toolu_3"}
            d    (ask/resolve-ask asked-decision read
                                  (assoc bash-opts :now 11 :projects-of (constantly #{"baston"})))]
        (is (nil? (:guard/granted d)))))
    (testing "a different session is still asked"
      (is (= :ask (:guard/verdict
                   (ask/resolve-ask asked-decision (bash :pre-tool "s-other" "toolu_9" "ls baston")
                                    (assoc bash-opts :now 12))))))))

(deftest a-post-tool-with-no-matching-pending-ask-grants-nothing
  (ask/resolve-ask asked-decision (bash :pre-tool "s-c" "toolu_1" "ls baston") (assoc bash-opts :now 0))
  (testing "another tool-use id"
    (ask/resolve-ask (gd/allow) (bash :post-tool "s-c" "toolu_X" "ls baston") (assoc bash-opts :now 1))
    (is (empty? (ask/session-grants))))
  (testing "the same tool-use id in another session"
    (ask/resolve-ask (gd/allow) (bash :post-tool "s-d" "toolu_1" "ls baston") (assoc bash-opts :now 2))
    (is (empty? (ask/session-grants))))
  (testing "no tool-use id at all"
    (ask/resolve-ask (gd/allow) (bash :post-tool "s-c" nil "ls baston") (assoc bash-opts :now 3))
    (is (empty? (ask/session-grants))))
  (testing "the same call id reported for another tool"
    (ask/resolve-ask (gd/allow) (assoc (bash :post-tool "s-c" "toolu_1" "ls baston") :tool/name "Read")
                     (assoc bash-opts :now 4))
    (is (empty? (ask/session-grants))))
  (testing "a call that was never asked about"
    (ask/clear-asks!)
    (ask/resolve-ask (gd/allow) (bash :post-tool "s-c" "toolu_1" "ls baston") (assoc bash-opts :now 5))
    (is (empty? (ask/session-grants)))))

(deftest a-post-tool-from-a-harness-that-is-not-a-native-asker-grants-nothing
  (ask/resolve-ask asked-decision (bash :pre-tool "s-h" "toolu_1" "ls baston") (assoc bash-opts :now 0))
  (ask/resolve-ask (gd/allow) (assoc (bash :post-tool "s-h" "toolu_1" "ls baston") :guard/harness :mcp)
                   (assoc bash-opts :now 1))
  (is (empty? (ask/session-grants))))

(deftest a-pending-ask-is-promoted-once-and-expires
  (testing "promoted once"
    (ask/resolve-ask asked-decision (bash :pre-tool "s-e" "toolu_1" "ls baston") (assoc bash-opts :now 0))
    (is (= 1 (count (ask/pending-asks))))
    (ask/resolve-ask (gd/allow) (bash :post-tool "s-e" "toolu_1" "ls baston") (assoc bash-opts :now 1))
    (is (empty? (ask/session-grants)) "spent, and never promoted to a permission (review step 1)")
    (is (empty? (ask/pending-asks)) "the pending ask is spent"))
  (testing "a PostToolUse after the pending window grants nothing"
    (ask/clear-asks!)
    (ask/resolve-ask asked-decision (bash :pre-tool "s-e" "toolu_2" "ls baston") (assoc bash-opts :now 0))
    (ask/resolve-ask (gd/allow) (bash :post-tool "s-e" "toolu_2" "ls baston")
                     (assoc bash-opts :now (inc ask/default-pending-ttl-ms)))
    (is (empty? (ask/session-grants)))))

(deftest revoking-a-permission-drops-the-pending-ask-that-would-regrant-it
  (ask/resolve-ask asked-decision (bash :pre-tool "s-r" "toolu_1" "ls baston") (assoc bash-opts :now 0))
  (ask/revoke-permission! "s-r" "baston")
  (is (empty? (ask/pending-asks)))
  (ask/resolve-ask (gd/allow) (bash :post-tool "s-r" "toolu_1" "ls baston") (assoc bash-opts :now 1))
  (is (empty? (ask/session-grants))))

(deftest scope-all-is-never-granted-through-a-post-tool
  (ask/resolve-ask asked-decision (bash :pre-tool "s-f" "toolu_1" "ls all") (assoc bash-opts :now 0))
  (is (empty? (ask/pending-asks)) "a call reaching `all` leaves nothing to promote")
  (ask/resolve-ask (gd/allow) (bash :post-tool "s-f" "toolu_1" "ls all") (assoc bash-opts :now 1))
  (is (empty? (ask/session-grants)))
  (is (= :ask (:guard/verdict (ask/resolve-ask asked-decision (bash :pre-tool "s-f" "toolu_2" "ls all")
                                                (assoc bash-opts :now 2))))))

(deftest only-the-session-grant-rule-leaves-a-pending-ask
  (let [other (gd/ask "x" {:guard/rule-id :guard/something-else})]
    (ask/resolve-ask other (bash :pre-tool "s-g" "toolu_1" "ls baston") (assoc bash-opts :now 0))
    (is (empty? (ask/pending-asks)))
    (ask/resolve-ask (gd/allow) (bash :post-tool "s-g" "toolu_1" "ls baston") (assoc bash-opts :now 1))
    (is (empty? (ask/session-grants)))))

;;; ---------------------------------------------------------------------------
;;; Antigravity: `decision force_ask` is prompted in its own UI. A yes there
;;; allows that one call; its PostToolUse is no evidence and grants nothing.
;;; ---------------------------------------------------------------------------

(deftest antigravity-is-a-native-asker
  (is (contains? ask/default-native-askers :antigravity)
      "Antigravity prompts in its own UI, so its ask is returned as is")
  (is (contains? ask/default-native-askers :claude-code)
      "and Claude Code stays one")
  (is (= #{:claude-code :antigravity} ask/default-native-askers)))

(def ^:private antigravity-event
  (assoc claude-event :guard/harness :antigravity))

(deftest an-antigravity-ask-is-returned-as-is-and-the-floor-still-asks
  (let [asked (atom [])
        c     (stub-consent :denied asked)
        d     (ask/resolve-ask asked-decision antigravity-event (opts c 1000))]
    (testing "the prompt answers the ask, not the consent channel"
      (is (= :ask (:guard/verdict d)))
      (is (= (:guard/rule-id asked-decision) (:guard/rule-id d)))
      (is (str/starts-with? (:guard/reason d) (:guard/reason asked-decision)))
      (is (empty? @asked)))
    (testing "the record of the prompt is no proof of a yes: the floor asks the operator"
      (let [d (ask/resolve-ask asked-decision floor-event (opts c 2000))]
        (is (= :deny (:guard/verdict d)))
        (is (nil? (:guard/granted d)))
        (is (gd/valid? d))
        (is (= 1 (count @asked)))))
    (testing "and asks again on a second arrival"
      (is (= :deny (:guard/verdict (ask/resolve-ask asked-decision floor-event (opts c 3000)))))
      (is (= 2 (count @asked))))))

(deftest an-antigravity-yes-is-for-one-call
  (let [o    (assoc bash-opts :projects-of (constantly #{"baston"}))
        call (fn [phase use-id tool]
               {:guard/harness :antigravity :guard/phase phase :session/id "s-ag"
                :tool/use-id use-id :tool/name tool :tool/input {"command" "ls baston"}})]
    (doseq [tool ["mcp__hive__memory" "Bash"]]
      (testing tool
        (ask/clear-asks!)
        (let [d (ask/resolve-ask asked-decision (call :pre-tool "c-1" tool) (assoc o :now 0))]
          (is (= :ask (:guard/verdict d)))
          (testing "the prompt says so, and promises no session"
            (is (str/includes? (:guard/reason d) ask/one-call-note))
            (is (not (str/includes? (:guard/reason d) ask/session-note)))
            (is (not (str/includes? (:guard/reason d) ask/per-call-note)))))
        (is (= 1 (count (ask/pending-asks))))
        (testing "the call that ran spends the prompt and grants nothing"
          (is (= (gd/allow) (ask/resolve-ask (gd/allow) (call :post-tool "c-1" tool) (assoc o :now 1))))
          (is (empty? (ask/pending-asks)))
          (is (empty? (ask/session-grants)))
          (is (= [] (ask/permissions 2))))
        (testing "the next call into the project is prompted for again"
          (let [d (ask/resolve-ask asked-decision (call :pre-tool "c-2" tool) (assoc o :now 3))]
            (is (= :ask (:guard/verdict d)))
            (is (nil? (:guard/granted d)))))))))

(deftest an-antigravity-post-tool-spends-only-its-own-prompt
  (doseq [[what change] {"another tool-use id"               {:tool/use-id "c-2"}
                         "another session"                   {:session/id "s-other"}
                         "a harness that is no native asker" {:guard/harness :mcp}}]
    (testing what
      (ask/clear-asks!)
      (ask/remember-pending! "c-1" "memory" {:session "s-ag" :projects #{"baston"}}
                             0 ask/default-pending-ttl-ms)
      (is (nil? (ask/observe-post-tool! (merge {:guard/harness :antigravity :guard/phase :post-tool
                                                :session/id "s-ag" :tool/use-id "c-1"
                                                :tool/name "mcp__hive__memory"}
                                               change)
                                        1 ask/default-native-askers)))
      (is (= 1 (count (ask/pending-asks))) "the prompt still waits")
      (is (empty? (ask/session-grants))))))
