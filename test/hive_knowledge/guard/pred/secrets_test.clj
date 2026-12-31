;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.secrets-test
  "Secret-hygiene predicates and the rule block that uses them. Fixtures are
   harmless strings: nothing here runs a command."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.guard.agent-scope]
            [hive-guard.core.engine :as engine]
            [hive-guard.core.examples :as gx]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.memory-source :as ms]
            [hive-guard.core.pred.secrets :as sec]))

(defn- sh-ev [cmd] {:tool/name "Bash" :tool/input {:command cmd}})
(defn- eval-ev [code] {:tool/name "mcp__hive__clojure_eval" :tool/input {:code code}})

;;; --- :pred/pass-store-access ---------------------------------------------------

(def ^:private pass-fires
  ["pass show infra/db" "pass infra/db" "pass" "pass -c infra/db" "pass otp infra/totp"
   "pass git log" "pass grep token" "pass find db" "pass ls" "pass edit x"
   "sudo pass -c x" "env FOO=1 pass otp y" "FOO=1 pass" "/usr/bin/pass ls"
   "time pass ls" "timeout 5 pass ls" "nohup pass ls" "xargs pass show"
   "cd /tmp && pass ls" "bash -c 'pass git log'" "ls | pass insert z"
   "echo $(pass show x)" "echo \"$(pass show x)\"" "x=`pass show y`"
   "gpg -d ~/.password-store/a.gpg" "gpg --decrypt $HOME/.password-store/a.gpg"
   "gpg ~/.password-store/a.gpg" "gpg2 -qd ~/.password-store/a.gpg"
   "cd ~/.password-store && gpg -d a.gpg" "bb -e '(shell \"pass show x\")'"])

(def ^:private pass-passes
  ["git commit -m 'pass show x'" "git commit -m \"never run pass show\""
   "grep -rn 'pass show' docs/" "grep pass file.txt" "echo bypass" "echo 'pass'"
   "echo '$(pass show x)'" "gpg --passphrase-file key.txt -d secret.gpg"
   "openssl enc -d -pass file:k" "passwd" "mypass ls" "gpg --list-keys"
   "kubectl create secret generic x --from-literal=password=p"])

(deftest pass-invocations-are-matched
  (doseq [c pass-fires]
    (is (sec/pass-store-access? (sh-ev c)) c)))

(deftest quoted-mentions-and-lookalikes-are-not
  (doseq [c pass-passes]
    (is (not (sec/pass-store-access? (sh-ev c))) c)))

(deftest eval-launchers-are-read-as-commands
  (doseq [code ["(clojure.java.shell/sh \"pass\" \"show\" \"x\")" "(sh \"pass\" \"ls\")"
                "(p/shell \"pass show x\")" "(babashka.process/process [\"pass\" \"show\" \"x\"])"
                "(sh \"bash\" \"-c\" \"pass show x\")"]]
    (is (sec/pass-store-access? (eval-ev code)) code))
  (doseq [code ["(println \"pass show x\")" "(str \"pass\" \"word\")"
                "(sh \"git\" \"commit\" \"-m\" \"pass show x\")" "(defn bypass [] 1)"]]
    (is (not (sec/pass-store-access? (eval-ev code))) code)))

(deftest gpg-inside-the-store-counts-by-cwd
  (is (sec/pass-store-access? (assoc (sh-ev "gpg -d a.gpg") :cwd "/srv/u/.password-store/infra")))
  (is (not (sec/pass-store-access? (assoc (sh-ev "gpg -d a.gpg") :cwd "/srv/u/backups")))))

;;; --- :pred/env-dump -------------------------------------------------------------

(def ^:private dump-fires
  ["env" "printenv" "printenv -0" "set" "export -p" "export" "declare -p" "declare -x"
   "typeset -p" "env | grep TOKEN" "env -i" "sudo env" "env FOO=1" "bash -c env"
   "echo \"$(env)\"" "cat /proc/self/environ" "strings /proc/1/environ"
   "tr '\\0' '\\n' < /proc/self/environ" "xargs -0 -a /proc/self/environ echo"
   "bb -e '(System/getenv)'"])

(def ^:private dump-passes
  ["env FOO=1 make" "env -u X cmd" "printenv HOME" "set -euo pipefail" "export FOO=1"
   "declare -p FOO" "echo /proc/self/environ" "git commit -m 'never cat /proc/self/environ'"
   "grep -rn 'printenv' ." "echo env" "[ -n \"${X:-}\" ] && echo set"
   "printenv X >/dev/null && echo set" "sudo -E make"])

(deftest shell-dumps-are-matched
  (doseq [c dump-fires]
    (is (sec/env-dump? (sh-ev c)) c)))

(deftest named-reads-and-mentions-are-not-dumps
  (doseq [c dump-passes]
    (is (not (sec/env-dump? (sh-ev c))) c)))

(deftest eval-getenv-without-a-name-is-a-dump
  (doseq [code ["(System/getenv)" "(into {} (System/getenv))" "(keys (System/getenv))"
                "(. System getenv)" "(sh \"env\")" "(slurp \"/proc/self/environ\")"]]
    (is (sec/env-dump? (eval-ev code)) code))
  (doseq [code ["(System/getenv \"HOME\")" "(println \"(System/getenv)\")"
                ";; (System/getenv)\n(+ 1 2)" "(sh \"env\" \"FOO=1\" \"make\")"]]
    (is (not (sec/env-dump? (eval-ev code))) code)))

(deftest predicates-are-total
  (is (false? (sec/pred-pass-store-access {} {})))
  (is (false? (sec/pred-env-dump {:tool/input {:command nil}} {})))
  (is (false? (sec/pred-env-dump {:tool/input "not a map"} {})))
  (is (contains? (gm/registered-preds) :pred/pass-store-access))
  (is (contains? (gm/registered-preds) :pred/env-dump)))

;;; --- the rule block --------------------------------------------------------------

(defn- secret-hygiene-rules
  "The rule block of the secret-hygiene memory entry, read through the same
   parser the memory source uses."
  []
  (ms/parse-rules
   {:id      "20261007145609-6b0d5878"
    :content (str "```guard-rule\n"
                  (slurp (io/resource "hive_knowledge/guard/secret_hygiene_rules.edn"))
                  "\n```")}))

(deftest the-rule-block-parses-and-holds-its-own-examples
  (let [rules  (secret-hygiene-rules)
        report (gx/audit rules)]
    (is (= #{:guard/ling-no-pass-secrets :guard/pass-secrets-notice :guard/no-pass-value-print
             :guard/ling-no-env-dump :guard/no-env-dump}
           (set (map :rule/id rules))))
    (is (= [] (:failed report)) (pr-str (remove #(= :ok (:status %)) (:results report))))))

(deftest value-printing-pass-forms
  (doseq [c ["pass infra/db" "pass show infra/db" "pass ls gitea/token" "pass list a/b"
             "pass otp infra/totp" "pass otp show x" "pass generate new/entry 24" "pass grep token"
             "sudo pass infra/db" "gpg -d ~/.password-store/a.gpg"]]
    (is (sec/pass-value-print? (sh-ev c)) c))
  (doseq [c ["pass" "pass ls" "pass find db" "pass -c infra/db" "pass show -c infra/db"
             "pass show --clip=2 x" "pass otp -c x" "pass generate -c new/entry" "pass git log"
             "pass insert x" "pass edit x" "pass rm x" "git commit -m 'pass ls gitea/token'"]]
    (is (not (sec/pass-value-print? (sh-ev c))) c)))

(defn- decision [agent tool input]
  (engine/decide (secret-hygiene-rules)
                 (cond-> {:guard/phase :pre-tool :guard/harness :mcp
                          :tool/name tool :tool/input input}
                   agent (assoc :agent/id agent))))

(defn- verdict [agent tool input]
  (:guard/verdict (decision agent tool input)))

(deftest ling-is-refused-coordinator-is-warned-for-pass
  (testing "a ling is refused every pass form, on every guarded tool"
    (is (= :deny (verdict "ling-7" "Bash" {:command "pass show infra/db"})))
    (is (= :deny (verdict "ling-7" "mcp__hive__bash" {:command "pass ls"})))
    (is (= :deny (verdict "ling-7" "mcp__hive__clojure_eval" {:code "(sh \"pass\" \"otp\" \"x\")"}))))
  (testing "the coordinator and a human session are warned, not refused"
    (is (= :warn (verdict "coordinator:42" "Bash" {:command "pass ls"})))
    (is (= :warn (verdict nil "Bash" {:command "pass git log"}))))
  (testing "a quoted mention is nobody's business"
    (is (not= :deny (verdict "ling-7" "Bash" {:command "git commit -m 'pass show x'"})))
    (is (not= :warn (verdict "coordinator:42" "Bash" {:command "git commit -m 'pass show x'"})))))

(deftest coordinator-is-refused-only-the-value-printing-forms
  (is (= :deny (verdict "coordinator:42" "Bash" {:command "pass infra/db"})))
  (is (= :deny (verdict nil "Bash" {:command "pass ls gitea/token"})))
  (is (= :warn (verdict "coordinator:42" "Bash" {:command "pass -c infra/db"})))
  (is (= :warn (verdict nil "Bash" {:command "pass find db"}))))

(deftest env-dumps-are-refused-for-everyone
  (is (= :deny (verdict "ling-7" "Bash" {:command "printenv"})))
  (is (= :deny (verdict "coordinator:42" "Bash" {:command "env"})))
  (is (= :deny (verdict "ling-7" "Bash" {:command "cp /proc/self/environ /tmp/x"})))
  (is (= :deny (verdict "coordinator:42" "Bash" {:command "cp /proc/self/environ /tmp/x"})))
  (is (= :deny (verdict nil "mcp__hive__clojure_eval" {:code "(into {} (System/getenv))"})))
  (is (not= :deny (verdict "ling-7" "Bash" {:command "printenv HOME"})))
  (is (not= :deny (verdict "ling-7" "mcp__hive__code" {:command "cider eval" :code "(System/getenv \"HOME\")"}))))

(deftest the-ling-reason-names-the-way-out
  (let [rules (secret-hygiene-rules)]
    (doseq [id [:guard/ling-no-pass-secrets :guard/ling-no-env-dump]]
      (is (= "lings never read or print secrets; ask the coordinator via ss"
             (:rule/reason (first (filter #(= id (:rule/id %)) rules)))))))
  (testing "a ling's refusal comes from the ling rule, so it carries that reason"
    (is (= :guard/ling-no-pass-secrets
           (:guard/rule-id (decision "ling-7" "Bash" {:command "pass ls"}))))
    (is (= "lings never read or print secrets; ask the coordinator via ss"
           (:guard/reason (decision "ling-7" "Bash" {:command "printenv"}))))))

(deftest no-reason-recommends-the-route-the-deny-refuses
  ;; :guard/no-pass-value-print refuses an agent that runs a script calling
  ;; pass (`bash x.sh`), so a warning that says "prefer a script that consumes
  ;; the secret at exec time" sends the coordinator straight into that deny
  ;; (hypothesis 20261102204321-65d07a94, triage 20261111101746-402c2f53).
  (let [rules (secret-hygiene-rules)
        reason (fn [id] (:rule/reason (first (filter #(= id (:rule/id %)) rules))))]
    (doseq [id [:guard/pass-secrets-notice :guard/no-pass-value-print]]
      (testing (str id)
        (is (not (re-find #"(?i)script that consumes" (reason id))))
        (is (re-find #"operator" (reason id)) "the reason names the route that works")))))
