;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.permission-contract-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.guard.permission :as p]
            [hive-dsl.result :as r]))

(defn- refusal-message [res]
  (is (r/err? res) (pr-str res))
  (is (= :guard/permission-invalid (:error res)))
  (:message res))

(deftest target-refusals-tell-the-operator-what-is-wrong
  (is (str/includes? (str (refusal-message (p/target {:session " " :project "hive"}))) "session"))
  (is (str/includes? (str (refusal-message (p/target {:session "s" :project "a/b"}))) "project id")))

(deftest target-accepts-underscore-and-dot-project-ids
  (testing "project ids are letters, digits, - _ and ."
    (is (= {:session "s" :project "hive_mcp"} (:ok (p/target {:session "s" :project "hive_mcp"}))))
    (is (= {:session "s" :project "hive.mcp"} (:ok (p/target {:session "s" :project "hive.mcp"}))))
    (is (r/err? (p/target {:session "s" :project "hive mcp"})))))

(deftest target-refuses-path-segment-project-ids
  (testing "a project id starts with a letter or digit, so . and .. are refused"
    (doseq [project ["." ".." "..." ".hidden" "-x" "_x"]]
      (is (r/err? (p/target {:session "s" :project project})) project))
    (is (= {:session "s" :project "9lives"} (:ok (p/target {:session "s" :project "9lives"}))))
    (is (= {:session "s" :project "a.."} (:ok (p/target {:session "s" :project "a.."})))
        "dots after a leading letter stay allowed, as in hive.mcp")))

(deftest agent-request-refusals-carry-their-reason
  (let [base {:session "s" :project "hive" :reason "why"}]
    (is (str/includes? (str (refusal-message (p/agent-request (assoc base :granted-by :human)))) "cannot supply a grant"))
    (is (str/includes? (str (refusal-message (p/agent-request (dissoc base :reason)))) "reason"))
    (is (str/includes? (str (refusal-message (p/agent-request (assoc base :duration "forever")))) "session or timed"))
    (is (str/includes? (str (refusal-message (p/agent-request (assoc base :duration "session" :minutes 5)))) "duration=timed"))
    (is (str/includes? (str (refusal-message (p/agent-request (assoc base :minutes 0))))
                       (str "between 1 and " p/max-minutes)))))

(deftest agent-request-takes-an-explicit-duration
  (let [base {:session "s" :project "hive" :reason "why"}]
    (is (= {:session "s" :project "hive" :duration :timed :minutes 30 :reason "why"}
           (:ok (p/agent-request (assoc base :duration "timed" :minutes 30)))))
    (is (= {:session "s" :project "hive" :duration :session :reason "why"}
           (:ok (p/agent-request (assoc base :duration "session")))))))

(deftest consent-request-names-the-tool
  (is (= "a project permission"
         (:tool (p/consent-request {:session "s" :project "hive" :duration :session :reason "why"})))))