;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.session-tools-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.pred.session-tools :as st]))

(def ^:private hp (str "mcp__" "hive__"))

(def ^:private lost-error
  (str "{\"content\":\"<tool_use_error>Error: No such tool" " available: " hp "memory. Its MCP server\"}"))

(def ^:private disconnect
  (str "{\"type\":\"text\",\"text\":\"The following " st/disconnect-notice ". Do not search for them:\\n" hp "auth\\n" hp "code\"}"))

(def ^:private reminder-disconnect
  (str "{\"content\":\"<system-reminder>\\nThe following " st/disconnect-notice ".\\n" hp "auth\"}"))

(def ^:private other-disconnect
  (str "{\"type\":\"text\",\"text\":\"The following " st/disconnect-notice ". Do not search for them:\\nmcp__pg_local__query\"}"))

(def ^:private quoted-error
  "The loss marker QUOTED inside a tool_use input, as the transcript stores
   it: inside a JSON string, so its quotes are escaped."
  (str "{\"type\":\"tool_use\",\"input\":{\"command\":\"printf '{\\\"content\\\":\\\"<tool_use_error>Error: No such tool"
       " available: " hp "bash'\"}}"))

(def ^:private quoted-notice
  "The disconnect notice quoted in the middle of an assistant message."
  (str "{\"type\":\"text\",\"text\":\"I saw: The following " st/disconnect-notice " " hp "auth\"}"))

(def ^:private reconnected (str "<local-command-stdout>Reconnected to " "hive.</local-command-stdout>"))

(def ^:private hive-call
  (str "{\"type\":\"tool_use\",\"id\":\"toolu_1\",\"name\":\"" hp "bash\",\"input\":{}}"))

(def ^:private back-again
  (str "15 " st/reconnect-notice " - names announced earlier): " hp "auth"))

(deftest a-loss-after-the-last-recovery-is-lost
  (is (st/tools-lost? (str hive-call "\n" lost-error)))
  (is (st/tools-lost? (str reconnected "\n" disconnect)))
  (testing "a failed hive call is a call followed by its loss"
    (is (st/tools-lost? (str hive-call lost-error)))))

(deftest a-recovery-after-the-loss-is-connected
  (is (not (st/tools-lost? (str disconnect "\n" reconnected))))
  (is (not (st/tools-lost? (str lost-error "\n" hive-call))))
  (is (not (st/tools-lost? (str disconnect "\n" back-again)))))

(deftest no-marker-or-another-server-is-connected
  (is (not (st/tools-lost? "")))
  (is (not (st/tools-lost? nil)))
  (is (not (st/tools-lost? (str hive-call "\nplain text"))))
  (testing "a disconnect notice that names no hive tool is not ours"
    (is (not (st/tools-lost? (str hive-call "\n" other-disconnect))))))

(deftest a-quoted-marker-is-not-a-loss
  (testing "the tool error quoted inside a command, after the last hive call"
    (is (not (st/tools-lost? (str hive-call "\n" quoted-error)))))
  (testing "the disconnect notice quoted mid-message"
    (is (not (st/tools-lost? (str hive-call "\n" quoted-notice)))))
  (testing "the system-reminder form of the notice is a real loss"
    (is (st/tools-lost? (str hive-call "\n" reminder-disconnect)))))

(deftest the-tail-is-the-end-of-the-file
  (let [f (java.io.File/createTempFile "transcript" ".jsonl")]
    (spit f (str (apply str (repeat 1000 "x")) lost-error))
    (is (= lost-error (subs (st/read-tail f (count lost-error)) 0)))
    (is (nil? (st/read-tail (io/file "/nonexistent/t.jsonl") 10)))))

(deftest an-event-without-a-session-reads-as-connected
  (is (false? (st/pred-session-hive-tools-lost {} {})))
  (is (false? (st/pred-session-hive-tools-lost {:session/id "../etc"} {})))
  (is (false? (st/pred-session-hive-tools-lost {:session/id "no-such-session-0000"} {}))))

(deftest registering-installs-the-predicate
  (st/register-preds!)
  (is (contains? (gm/registered-preds) :pred/session-hive-tools-lost)))
