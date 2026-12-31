;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-knowledge.guard.scope-mutation-kills-test
  "Pins the shell-command readings of the scope guards that mutation testing
   showed untested (hive-assay mutation run 2026-11-20, card
   20261120182441-1bbe7dc2): a git invoked by full path, the -C operand, and
   the main-checkout switch predicate itself."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.guard.agent-scope :as as]
            [hive-knowledge.guard.pred.project-scope :as ps]))

(defn- tmp-dir []
  (.toFile (java.nio.file.Files/createTempDirectory "guard-scope" (make-array java.nio.file.attribute.FileAttribute 0))))

(defn- world []
  (let [root   (tmp-dir)
        main   (io/file root "main")
        linked (io/file root "linked")]
    (.mkdirs (io/file main ".git"))
    (.mkdirs linked)
    (spit (io/file linked ".git") "gitdir: /elsewhere/.git/worktrees/linked\n")
    {:root (str root) :main (str main) :linked (str linked)}))

(defn- switch? [command cwd]
  (as/pred-git-switch-in-main-checkout {:tool/input {:command command} :cwd cwd} {}))

(deftest git-switch-in-a-main-checkout-is-caught
  (let [{:keys [root main linked]} (world)]
    (testing "the predicate fires in a main checkout"
      (is (true? (switch? "git switch feature" main)))
      (is (true? (switch? "git checkout -b x" main))))
    (testing "a git called by its full path is still git"
      (is (true? (switch? "/usr/bin/git switch feature" main)))
      (is (= [main] (as/switch-dirs "/usr/bin/git checkout x" main))))
    (testing "cd and -C move the directory judged"
      (is (true? (switch? "cd main && git switch x" root)))
      (is (true? (switch? (str "git -C " main " switch x") linked)))
      (is (true? (switch? "/bin/cd main && git switch x" root)) "a cd by full path is still cd"))
    (testing "what it must not catch"
      (is (false? (switch? "git switch feature" linked)) "a linked worktree may switch")
      (is (false? (switch? "git status" main)))
      (is (false? (switch? "echo git switch" main))))))

(deftest by-agent-judges-agents-only
  (let [{:keys [main]} (world)
        spec {:match/and-pred :pred/git-switch-in-main-checkout :match/agent-allow-re "coordinator.*"}
        ev   (fn [agent-id] {:tool/input {:command "git switch x"} :cwd main :agent/id agent-id})]
    (as/register-preds!)
    (is (true? (as/pred-by-agent (ev "ling-7") spec)))
    (is (false? (as/pred-by-agent (ev "coordinator:1") spec)) "an allowed agent is not judged")
    (is (false? (as/pred-by-agent (assoc (ev "ling-7") :cwd (str main "/../")) (assoc spec :match/and-pred :pred/none)))
        "an unknown inner predicate holds nothing")))

(deftest shell-paths-follow-git-dash-C
  (is (some #{"/w/sub"} (ps/shell-paths "git -C sub status" "/w" "/h"))
      "a relative -C operand is a path the command reaches")
  (is (some #{"/w/sub"} (ps/shell-paths "/usr/bin/git -C sub log" "/w" "/h"))
      "so is one given to a git called by its full path")
  (is (some #{"/w/other"} (ps/shell-paths "/bin/cd other && ls" "/w" "/h"))
      "a cd by full path moves the directory too")
  (is (not (some #{"/w/sub"} (ps/shell-paths "echo -C sub" "/w" "/h")))
      "-C belongs to git only"))

(deftest shell-paths-skip-only-a-listed-main-classpath
  (is (= #{2} (ps/classpath-operand-indices ["bb" "-cp" "cp" "-m" "hive-agent.ss-monitor"]))
      "the operand after -cp is skipped, not -cp itself or any other token")
  (is (= #{2} (ps/classpath-operand-indices ["bb" "-classpath" "cp" "-m" "hive-agent.ss-monitor"])))
  (is (= #{} (ps/classpath-operand-indices ["bb" "-cp" "cp" "-m" "other.main"]))
      "an unlisted main exempts nothing")
  (is (= #{} (ps/classpath-operand-indices ["bb" "-cp" "cp" "hive-agent.ss-monitor"]))
      "the main must follow -m")
  (is (= #{} (ps/classpath-operand-indices ["bb" "-m" "hive-agent.ss-monitor" "-cp"]))
      "a trailing -cp has no operand")
  (is (= #{} (ps/classpath-operand-indices ["bb" "-m" "hive-agent.ss-monitor" "-x" "/w/sub"]))
      "only -cp and -classpath name a classpath")
  (is (= ["/w/out"] (ps/shell-paths "bb -cp ./cp -m hive-agent.ss-monitor --path ./out" "/w" "/h")))
  (is (= ["/w/cp" "/w/out"] (ps/shell-paths "bb -cp ./cp -m other.main --path ./out" "/w" "/h")))
  (is (= ["/w/cp"] (ps/shell-paths "bb -cp ./cp" "/w" "/h"))
      "a -cp with no -m in the segment is still a path"))
