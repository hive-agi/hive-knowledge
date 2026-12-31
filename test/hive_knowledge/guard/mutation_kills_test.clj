;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-knowledge.guard.mutation-kills-test
  "Pins guard contracts that mutation testing showed untested (hive-assay
   mutation run 2026-11-20, card 20261120182441-1bbe7dc2): rule parsing that
   decides a waiver's scope, the operator's consent text, expiry boundaries,
   revoke, and the permission consent path."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-dsl.result :as r]
            [hive-knowledge.guard.ask :as ask]
            [hive-knowledge.guard.permission :as p]
            [hive-knowledge.guard.waiver :as w]
            [hive-knowledge.host.cloak :as consent]
            [hive-knowledge.guard.consent-stub :as stub]))

(use-fixtures :each (fn [f] (ask/clear-asks!) (try (f) (finally (ask/clear-asks!)))))

;; ---------------------------------------------------------------- waiver scope

(deftest parse-rule-never-widens-one-rule-to-all
  (is (= :x/y (w/parse-rule "x/y")))
  (is (= :x/y (w/parse-rule ":x/y")))
  (is (= :x/y (w/parse-rule "  :x/y ")))
  (is (= :all (w/parse-rule "all")))
  (is (= :all (w/parse-rule " all ")))
  (is (= :k/z (w/parse-rule :k/z)))
  (is (nil? (w/parse-rule "")))
  (is (nil? (w/parse-rule "  ")))
  (is (nil? (w/parse-rule nil)))
  (is (nil? (w/parse-rule 42))))

(deftest agent-request-keeps-the-named-rule-and-reason
  (let [ok (:ok (w/agent-request {:session "s" :rule "x/y" :minutes 5 :reason "fix it"}))]
    (is (= {:session-id "s" :rule :x/y :ttl-ms (* 5 60000) :reason "fix it"} ok)
        "a request for one rule stays a request for that rule"))
  (testing "a refused shape stays refused"
    (is (r/err? (w/agent-request {:session "" :rule "x/y" :reason "r"})))
    (is (= :guard/waiver-unwaivable
           (:error (w/agent-request {:session "s" :rule (str (symbol w/self-grant-rule-id)) :reason "r"}))))
    (is (= :guard/waiver-invalid (:error (w/agent-request {:session "s" :rule "" :reason "r"}))))))

(deftest consent-text-names-exactly-what-is-granted
  (is (= {:kind :guard-ask :tool "a guard waiver"
          :call "for session s1: rule x/y stops refusing for 5 min"
          :rule-id "x/y" :reason "why"}
         (w/consent-request {:session-id "s1" :rule :x/y :ttl-ms (* 5 60000) :reason "why"})))
  (is (= {:kind :guard-ask :tool "a guard waiver"
          :call "for session s1: every waivable rule stops refusing for 15 min"
          :rule-id "all" :reason "why"}
         (w/consent-request {:session-id "s1" :rule :all :ttl-ms (* 15 60000) :reason "why"}))))

(deftest grant-command-quotes-the-rule
  (is (= "hive-guard-grant s1 x/y 10" (w/grant-command "s1" :x/y 10)))
  (is (= "hive-guard-grant s1 all 10" (w/grant-command "s1" :all 10))))

(deftest waiver-expiry-boundary
  (let [wv (w/waiver {:session-id "s" :rule :x/y :granted-by :human} 1000 500)]
    (is (= 1500 (:waiver/expires-at wv)))
    (is (false? (w/expired? nil 2000)) "no waiver is not an expired waiver")
    (is (false? (w/expired? wv 1499)))
    (is (true? (w/expired? wv 1500)) "at expires-at it is gone")
    (is (true? (w/active? wv 1499)))
    (is (false? (w/active? wv 1500)))))

(deftest revoke-removes-only-that-waiver
  (let [store (-> w/empty-store
                  (w/grant {:session-id "s" :rule :a/b :consent (stub/evidence {}) :ttl-ms 1000} 0) :ok
                  (w/grant {:session-id "s" :rule :c/d :consent (stub/evidence {}) :ttl-ms 1000} 0) :ok)
        after (w/revoke store "s" :a/b)]
    (is (= 2 (count store)))
    (is (= #{["s" :c/d]} (set (keys after))))
    (is (= (get store ["s" :c/d]) (get after ["s" :c/d])))))

(deftest ttl-ceiling-is-inclusive
  (is (r/ok? (w/validate-shape {:session-id "s" :rule :x/y :ttl-ms w/max-ttl-ms})))
  (is (= :guard/waiver-invalid
         (:error (w/validate-shape {:session-id "s" :rule :x/y :ttl-ms (inc w/max-ttl-ms)})))))

;; ---------------------------------------------------------------- ask: one-shot prompts and expiry

(deftest a-remembered-ask-is-taken-once-and-not-at-expiry
  (ask/remember-ask! "fp1" 1000 100)
  (is (= {:exp 1100 :grant nil} (ask/take-ask! "fp1" 1099)))
  (is (nil? (ask/take-ask! "fp1" 1099)) "exactly once")
  (ask/remember-ask! "fp2" 1000 100)
  (is (nil? (ask/take-ask! "fp2" 1100)) "at its expiry it grants nothing")
  (ask/remember-ask! "fp3" 1000 100 {:session "s" :projects #{"p"}})
  (is (true? (ask/consume-ask! "fp3" 1050)))
  (is (false? (ask/consume-ask! "fp3" 1050))))

(deftest remembering-drops-expired-records
  (ask/remember-ask! "old" 1000 100)
  (ask/remember-ask! "new" 1100 100)
  (is (nil? (ask/take-ask! "old" 1050)) "the record expiring at 1100 was dropped when 'new' was remembered at 1100")
  (is (some? (ask/take-ask! "new" 1150))))

;; ---------------------------------------------------------------- ask: session grants

(deftest session-grants-are-exact
  (testing "without evidence of a yes, nothing is granted (review step 2)"
    (is (nil? (ask/grant-session! {:session "s" :projects #{"a" "b"}} 10)))
    (is (empty? (ask/session-grants))))
  (is (nil? (ask/grant-session! {:session "s" :projects #{"a" "b"}} 10 (stub/evidence {}))))
  (is (true? (ask/session-granted? {:session "s" :projects #{"a"}} 20)))
  (is (true? (ask/session-granted? {:session "s" :projects #{"a" "b"}} 20)))
  (is (false? (ask/session-granted? {:session "s" :projects #{"a" "c"}} 20)) "every project must be granted")
  (is (false? (ask/session-granted? {:session "t" :projects #{"a"}} 20)) "another session has nothing")
  (is (false? (ask/session-granted? {:session "s" :projects #{}} 20)) "an empty set is not a grant")
  (ask/grant-session! {:session "" :projects #{"z"}} 10 (stub/evidence {}))
  (ask/grant-session! {:session "u" :projects #{}} 10 (stub/evidence {}))
  (is (= #{["s" "a"] ["s" "b"]} (ask/session-grants))))

(deftest wall-clock-arities-grant-and-check
  (ask/grant-session! {:session "wc" :projects #{"p"}} (System/currentTimeMillis) (stub/evidence {}))
  (is (true? (ask/session-granted? {:session "wc" :projects #{"p"}})))
  (is (false? (ask/session-granted? {:session "wc" :projects #{"q"}}))))

;; ---------------------------------------------------------------- ask: native-asker pending prompts

(def tool-key #'ask/tool-key)

(deftest pending-prompts-keep-live-records-and-drop-expired
  (let [g {:session "s" :projects #{"p"}}]
    (ask/remember-pending! "u1" (tool-key "Bash") g 1000 1000)
    (ask/remember-pending! "u2" (tool-key "Bash") g 1100 1000)
    (is (= #{["s" "u1"] ["s" "u2"]} (set (keys (ask/pending-asks)))) "a live record survives the next one")
    (ask/remember-pending! "u3" (tool-key "Bash") g 2000 1000)
    (is (= #{["s" "u2"] ["s" "u3"]} (set (keys (ask/pending-asks)))) "at its expiry u1 is dropped")))

(defn- post-tool [uid]
  {:guard/phase :post-tool :guard/harness :claude :session/id "s" :tool/use-id uid :tool/name "Bash"})

(deftest a-pending-prompt-grants-only-before-expiry
  (let [g {:session "s" :projects #{"p"}}]
    (ask/remember-pending! "late" (tool-key "Bash") g 1000 100)
    (is (nil? (ask/observe-post-tool! (post-tool "late") 1100 #{:claude})) "at its expiry it grants nothing")
    (is (false? (ask/session-granted? g 1100)))
    (ask/remember-pending! "ok" (tool-key "Bash") g 1000 100)
    (is (nil? (ask/observe-post-tool! (post-tool "ok") 1099 #{:claude}))
        "a PostToolUse is no evidence of a person's yes: it grants nothing (review step 1)")
    (is (false? (ask/session-granted? g 1099)))
    (is (empty? (ask/pending-asks)) "but the pending prompt is spent")
    (is (nil? (ask/observe-post-tool! (post-tool "ok") 1099 #{:claude})) "spent once")))

;; ---------------------------------------------------------------- ask: permission through consent

(def req {:session "s" :project "hive-assay" :reason "need it"})

(deftest permission-needs-a-yes
  (testing "no consent channel installs nothing"
    (is (= :guard/permission-refused (:error (ask/request-permission! req {}))))
    (is (empty? (ask/permissions 0))))
  (testing "a no installs nothing"
    (let [asker (stub/asker :test (fn [_] (r/err :seal/denied {:message "nope"})))
          res (ask/request-permission! req {:consent asker :clock (constantly 5)})]
      (is (= :guard/permission-refused (:error res)))
      (is (re-find #"nope" (:message res)))
      (is (empty? (ask/permissions 0)))))
  (testing "a yes installs exactly the asked permission, the prompt naming it"
    (let [seen (atom nil)
          asker (stub/asker :test (fn [rq] (reset! seen rq) (r/ok :granted)))
          res (ask/request-permission! req {:consent asker :clock (constantly 7)})]
      (is (r/ok? res))
      (is (= {:session "s" :project "hive-assay" :duration :session :reason "need it"
              :granted-by stub/approver :approved-via :stub-dialog :granted-at 7 :expires-at nil}
             (dissoc (:ok res) :consent)))
      (is (= (dissoc (stub/evidence :test @seen) :consent/asked-at :consent/answered-at)
             (dissoc (:consent (:ok res)) :consent/asked-at :consent/answered-at))
          "the permission carries the evidence of the yes it was granted on")
      (is (= "for session s into project hive-assay for the rest of this session" (:call @seen)))
      (is (= [(:ok res)] (ask/permissions 8)))))
  (testing "a consent channel that throws installs nothing"
    (ask/clear-asks!)
    (let [asker (stub/asker :test (fn [_] (throw (ex-info "down" {}))))]
      (is (= :guard/permission-refused (:error (ask/request-permission! req {:consent asker}))))
      (is (empty? (ask/permissions 0))))))

;; ---------------------------------------------------------------- permission values

(deftest timed-permission-expiry-boundary
  (let [g (p/grant {:session "s" :project "p" :duration :timed :minutes 2} 1000 (stub/evidence {}))]
    (is (= 121000 (:expires-at g)))
    (is (true? (p/active? g 120999)))
    (is (false? (p/active? g 121000)))
    (is (false? (p/active? nil 0)))
    (is (true? (p/active? (p/grant {:session "s" :project "p" :duration :session} 0 (stub/evidence {})) Long/MAX_VALUE)))))

(deftest permission-minutes-bounds
  (is (r/ok? (p/agent-request {:session "s" :project "p" :minutes 1 :reason "r"})))
  (is (r/ok? (p/agent-request {:session "s" :project "p" :minutes p/max-minutes :reason "r"})))
  (is (r/err? (p/agent-request {:session "s" :project "p" :minutes 0 :reason "r"})))
  (is (r/err? (p/agent-request {:session "s" :project "p" :minutes (inc p/max-minutes) :reason "r"})))
  (is (r/err? (p/agent-request {:session "s" :project "all" :reason "r"})) "never all projects")
  (is (r/err? (p/agent-request {:session "s" :project "../x" :reason "r"})) "never a path")
  (is (r/err? (p/agent-request {:session "s" :project "p" :reason "r" :granted-by :human}))
      "a request cannot carry its own grant"))

(deftest permission-consent-text-names-the-duration
  (is (= "for session s into project p for 30 minutes"
         (:call (p/consent-request {:session "s" :project "p" :duration :timed :minutes 30 :reason "r"}))))
  (is (= "guard/session-project-scope"
         (:rule-id (p/consent-request {:session "s" :project "p" :duration :session :reason "r"})))))
