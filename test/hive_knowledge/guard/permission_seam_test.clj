;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-knowledge.guard.permission-seam-test
  "An agent rooted in a different workspace asks once for project access.
   Exercise the real MCP decoder, filesystem project predicate, guard seam,
   tool handler and an injected operator/clock; no live rules or stores."
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.protocol :as proto]
            [hive-dsl.result :as r]
            [hive-guard.core.source :as source]
            [hive-knowledge.guard.addon :as ga]
            [hive-knowledge.guard.ask :as ask]
            [hive-knowledge.guard.isolated-ledger :as il]
            [hive-knowledge.guard.pred.project-scope :as scope]
            [hive-knowledge.guard.projection.mcp :as mcp]
            [hive-knowledge.host.cloak :as consent]
            [hive-knowledge.guard.consent-stub :as stub]))

(use-fixtures :each il/isolated-ledger
  (fn [f] (ask/clear-asks!) (try (f) (finally (ask/clear-asks!)))))

(defn- call [addon params]
  (let [res ((:handler (first (proto/tools addon))) params)]
    (assoc (json/parse-string (get-in res [:content 0 :text]) true) :error? (:isError res))))

(defn- with-world [f]
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory "guard-permission-"
                     (make-array java.nio.file.attribute.FileAttribute 0)))
        origin (io/file dir "bookstore")
        assay (io/file dir "hive-assay")
        other (io/file dir "other")
        asked (atom [])
        answer (atom (r/err :seal/denied {:message "no"}))
        clock (atom 1000)
        addon (ga/make-addon)]
    (try
      (doseq [[d id] [[origin "bookstore"] [assay "hive-assay"] [other "other"]]]
        (.mkdirs d)
        (spit (io/file d ".hive-project.edn") (pr-str {:project-id id})))
      (scope/register-preds!)
      (is (:success?
           (proto/initialize! addon
             {:mode :enforce :ledger-path false :clock #(deref clock)
              :sources [(source/make-inline-source :test/permissions
                          [{:rule/id :guard/session-project-scope
                            :rule/phases #{:pre-tool}
                            :rule/match {:match/pred :pred/outside-session-projects}
                            :rule/verdict :ask :rule/reason "outside session projects"}
                           {:rule/id :test/other-ask :rule/phases #{:pre-tool}
                            :rule/match {:match/tool ["sensitive"]}
                            :rule/verdict :ask :rule/reason "separate consent"}
                           {:rule/id :test/deny :rule/phases #{:pre-tool}
                            :rule/match {:match/tool ["forbidden"]}
                            :rule/verdict :deny :rule/reason "still forbidden"}])]
              :ask {:consent (stub/asker :test (fn [req] (swap! asked conj req) @answer))}})))
      (let [event (fn [tool input]
                    {:tool tool :input input :cwd (str origin) :caller-id "ling-assay"
                     :agent-id "coordinator"})
            query (fn [command] (event "memory" {:command command :scope "hive-assay"}))]
        (f {:addon addon :origin origin :assay assay :other other :asked asked
            :answer answer :clock clock :event event :query query}))
      (finally
        (proto/shutdown! addon)
        (doseq [file (reverse (file-seq dir))] (io/delete-file file true))))))

(def request {:command "permission" :session "ling-assay" :project "hive-assay"
              :reason "Work on assay from the bookstore session"})

(deftest mcp-session-comes-from-a-stable-caller-never-a-role-claim
  (let [base {:tool "memory" :input {}}]
    (doseq [[raw sid] [[{:caller-id "ling-assay" :agent-id "spoofed"} "ling-assay"]
                       [{:verified-caller-id "verified" :caller-id "forged"} "verified"]
                       [{:input {:_caller_id "stamped"}} "stamped"]
                       [{:session-id "hook-session" :caller-id "ling-assay"} "hook-session"]
                       [{:session-id "" :caller-id "ling-assay"} "ling-assay"]
                       [{:agent-id "ling-assay"} nil]
                       [{:caller-id "" :agent-id "ling-assay"} nil]]]
      (is (= sid (:session/id (mcp/->event (merge base raw)))) (pr-str raw)))))

(deftest one-ordinary-yes-covers-later-mcp-tools-for-the-project
  (with-world
    (fn [{:keys [answer asked query event assay]}]
      (reset! answer (r/ok :granted))
      (is (= :allow (:guard/verdict (ga/decide :mcp (query "query")))))
      (reset! answer (r/err :seal/denied {:message "no"}))
      (doseq [raw [(query "search")
                   (event "code" {:command "carto search" :scope "hive-assay"})
                   (event "bash" {:command (str "ls " assay)})
                   (event "git" {:command "status" :directory (str assay)})]]
        (let [d (ga/decide :mcp raw)]
          (is (= :allow (:guard/verdict d)))
          (is (= :session (:guard/granted d)))))
      (is (= 1 (count @asked))))))

(deftest explicit-session-permission-is-reusable-and-revocable
  (with-world
    (fn [{:keys [addon asked answer query event]}]
      (let [d (ga/decide :mcp (query "query"))]
        (is (= :deny (:guard/verdict d)))
        (is (.contains (:guard/reason d)
                       "project command=\"guard permission\" session=ling-assay project=hive-assay")))
      (reset! asked [])
      (reset! answer (r/ok :granted))
      (let [out (call addon request)]
        (is (true? (:granted? out)))
        (is (= "session" (:duration out)))
        (is (nil? (:expires-at out))))
      (reset! answer (r/err :seal/denied {:message "no"}))
      (doseq [command ["query" "search" "get"]]
        (let [d (ga/decide :mcp (query command))]
          (is (= :allow (:guard/verdict d)))))
      (is (= 1 (count @asked)))
      (is (= 1 (get-in (ga/status) [:permissions :active])))
      (is (= 1 (count (:permissions (call addon {:command "permissions"})))))
      (testing "permission covers only the named session, project and ask rule"
        (doseq [raw [(assoc (query "query") :caller-id "other-ling")
                     (event "memory" {:scope "other"})
                     (event "memory" {:scope "all"})
                     (event "sensitive" {})
                     (event "forbidden" {})]]
          (let [d (ga/decide :mcp raw)]
            (is (= :deny (:guard/verdict d))))))
      (let [out (call addon {:command "revoke-permission" :session "ling-assay" :project "hive-assay"})]
        (is (true? (:revoked? out))))
      (let [d (ga/decide :mcp (query "search"))]
        (is (= :deny (:guard/verdict d)))))))

(deftest timed-permission-is-not-renewed-by-tool-use
  (with-world
    (fn [{:keys [addon answer asked clock query]}]
      (reset! answer (r/ok :granted))
      (let [out (call addon (assoc request :minutes 2))]
        (is (= 121000 (:expires-at out)))
        (is (= "timed" (:duration out))))
      (reset! answer (r/err :seal/denied {:message "no"}))
      (reset! clock 120999)
      (is (= :allow (:guard/verdict (ga/decide :mcp (query "search")))))
      (is (= 1 (count @asked)))
      (reset! clock 121000)
      (is (empty? (:permissions (call addon {:command "permissions"}))))
      (is (= :deny (:guard/verdict (ga/decide :mcp (query "query")))))
      (is (= 2 (count @asked))))))

(deftest refusal-and-invalid-requests-install-nothing
  (with-world
    (fn [{:keys [addon asked query]}]
      (is (false? (:granted? (call addon request))))
      (reset! asked [])
      (doseq [bad [{:minutes 0} {:project "all"} {:granted_by "human"}
                   {:expires-at 99999999} {:session ""} {:duration "forever"}]]
        (is (true? (:error? (call addon (merge request bad))))))
      (is (empty? @asked))
      (is (empty? (ga/permissions)))
      (is (= :deny (:guard/verdict (ga/decide :mcp (query "query"))))))))

(deftest a-native-yes-and-later-permitted-calls-reach-the-floor
  (let [decision {:guard/verdict :ask :guard/rule-id :guard/session-project-scope
                  :guard/reason "outside"}
        hook {:guard/harness :claude-code :guard/phase :pre-tool :session/id "hook-uuid"
              :tool/name "mcp__hive__memory" :tool/input {:command "query" :scope "hive-assay"}}
        floor {:guard/harness :mcp :guard/phase :pre-tool :session/id "hook-uuid"
               :tool/name "memory" :tool/input {:command "query" :scope "hive-assay"}}
        opts {:consent (consent/deny-consent)
              :projects-of (fn [_ _] #{"hive-assay"}) :now 0}]
    (is (= :ask (:guard/verdict (ask/resolve-ask decision hook opts))))
    (is (empty? (ask/session-grants)) "a prompt is not a grant")
    (is (= :deny (:guard/verdict (ask/resolve-ask decision (assoc floor :session/id "ling-assay")
                                                  (assoc opts :now 1))))
        "another session's identical call is not that prompt's yes (review step 3)")
    (ask/resolve-ask decision hook opts)
    (is (= :deny (:guard/verdict (ask/resolve-ask decision floor (assoc opts :now 1))))
        "the same session's floor call is asked, not allowed by the native record (review 20261204195452-7e756fa9)")
    (is (empty? (ask/session-grants)) "and nothing is granted")
    (let [hook2 (assoc-in hook [:tool/input :command] "search")]
      (is (= :ask (:guard/verdict (ask/resolve-ask decision hook2 (assoc opts :now 2))))
          "the next call is asked again"))))

(deftest a-native-handoff-cannot-outlive-or-widen-a-timed-permission
  (let [decision {:guard/verdict :ask :guard/rule-id :guard/session-project-scope
                  :guard/reason "outside"}
        hook {:guard/harness :claude-code :guard/phase :pre-tool :session/id "hook"
              :tool/name "mcp__hive__memory" :tool/input {:command "query" :scope "hive-assay"}}
        floor (assoc hook :guard/harness :mcp :session/id "transport" :tool/name "memory")
        opts {:consent (consent/deny-consent) :projects-of (fn [_ _] #{"hive-assay"})}
        approve #(ask/request-permission! {:session "hook" :project "hive-assay"
                                          :minutes 1 :reason "test"}
                                          {:consent (stub/asker :test (constantly (r/ok :granted)))
                                           :clock (constantly 0)})]
    (is (:ok (approve)))
    (is (= :allow (:guard/verdict (ask/resolve-ask decision hook (assoc opts :now 59999)))))
    (is (= :deny (:guard/verdict (ask/resolve-ask decision floor (assoc opts :now 60000)))))
    (is (empty? (ask/permissions 60000)))
    (approve)
    (ask/resolve-ask decision hook (assoc opts :now 1))
    (ask/revoke-permission! "hook" "hive-assay")
    (is (= :deny (:guard/verdict (ask/resolve-ask decision floor (assoc opts :now 2)))))
    (is (empty? (ask/permissions 2)))))

(deftest consent-failures-never-install-permissions
  (doseq [asker [nil (consent/deny-consent)
                 (stub/asker :test (fn [_] (throw (ex-info "offline" {}))))]]
    (let [res (ask/request-permission! (dissoc request :command) {:consent asker})]
      (is (= :guard/permission-refused (:error res)))
      (is (empty? (ask/permissions))))))

(deftest expiry-starts-at-the-yes-and-routing-metadata-does-not-change-scope
  (let [clock (atom 0)
        req (assoc (dissoc request :command) :minutes 2)
        asker (stub/asker :test (fn [_] (reset! clock 5000) (r/ok :granted)))
        g (:ok (ask/request-permission! req {:consent asker :clock #(deref clock)}))]
    (is (= 5000 (:granted-at g)))
    (is (= 125000 (:expires-at g))))
  (ask/clear-asks!)
  (with-world
    (fn [{:keys [addon answer asked query origin]}]
      (reset! answer (r/ok :granted))
      (let [out (call addon (assoc request :directory (str origin) :_caller_id "ling-assay"
                                  :agent_id "coordinator"))]
        (is (true? (:granted? out))))
      (reset! answer (r/err :seal/denied {:message "no"}))
      (is (= :allow (:guard/verdict (ga/decide :mcp (query "search")))))
      (is (= 1 (count @asked))))))

(deftest non-native-approval-prompts-state-the-session-grant
  (let [asked (atom [])
        decision {:guard/verdict :ask :guard/rule-id :guard/session-project-scope
                  :guard/reason "outside"}
        event {:guard/harness :codex :guard/phase :pre-tool :session/id "codex-1"
               :tool/name "Bash" :tool/input {:command "ls"}}
        opts {:now 10 :projects-of (fn [_ _] #{"hive-assay"})
              :consent (stub/asker :test (fn [req] (swap! asked conj req) (r/ok :granted)))}]
    (ask/resolve-ask decision event opts)
    (is (.contains (:reason (first @asked)) "rest of this session"))
    (is (not (.contains (:reason (first @asked)) "this one call only")))
    (is (= 10 (:granted-at (first (ask/permissions 10)))))))
