;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.identity-scope-test
  "`:pred/git-identity-pattern`: the commit-identity regex judges the command a
   shell runs, never the message a heredoc or `-m` carries.

   Friction 20261127232833-628d6341: `git commit -F -` with a heredoc body that
   quoted identity-like text was refused. Friction 20261128015750-22efe0aa: a
   read-only `git config user.name` was refused.

   `identity-regex` is the regex of guard-rule entry 20261112151238-371614ae as
   it reads today, plus one lookahead for a redirect operator after a read
   (`git config user.name 2>&1`). Every example the entry lists as firing must
   still fire."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.host-preds :as host-preds]
            [hive-knowledge.guard.identity-scope :as scope]))

(def identity-regex
  (str "(?i)(\\bcommit\\b[^\\n]*?--author[= ]|\\s-c\\s+\\\\*+[\"']?+user\\.(name|email)="
       "|\\bGIT_(AUTHOR|COMMITTER)_(NAME|EMAIL)="
       "|\\bconfig\\s+(--(local|global|system|worktree)\\s+)*user\\.(name|email)\\s+)"
       "\\\\*+[\"']?+(?!(Pedro Gomes|someone-public@example\\.com|second1@example\\.com)\\b)"
       "(?![&|;)]|\\d*[<>]|\\\\*[\"']?\\s*$)"))

(def old-regex
  (str "(?i)(\\bcommit\\b[^\\n]*?--author[= ]|\\s-c\\s+\\\\*+[\"']?+user\\.(name|email)="
       "|\\bGIT_(AUTHOR|COMMITTER)_(NAME|EMAIL)="
       "|\\bconfig\\s+(--(local|global|system|worktree)\\s+)*user\\.(name|email)\\s+)"
       "\\\\*+[\"']?+(?!(Pedro Gomes|someone-public@example\\.com|second1@example\\.com)\\b)"
       "(?![&|;)]|\\\\*[\"']?\\s*$)"))

(def pred (:pred/git-identity-pattern host-preds/predicates))

(defn- fires?
  ([command] (fires? identity-regex command))
  ([regex command]
   (pred {:tool/name "Bash" :tool/input {:command command}}
         {:match/identity-pattern regex})))

(defn- old-fires?
  [command]
  (boolean (re-find (re-pattern old-regex) (pr-str {:command command}))))

(def entry-fires
  "The five examples of the entry's :rule/examples :fires, plus the other
   spellings its text names."
  ["git config user.name 'Kevin Raymond'"
   "git config --local user.email kevin@example.com"
   "git -c user.name=Kevin commit -m x"
   "GIT_AUTHOR_NAME=Kevin git commit -m x"
   "git commit --author='Kevin Raymond <k@x.com>' -m x"
   "git config --global user.name Kevin"
   "GIT_COMMITTER_EMAIL=k@x.com git commit -m x"
   "git commit -m x --author=Kevin"])

(def entry-passes
  ["git config user.name"
   "git config --get user.email"
   "git config --unset user.name"
   "git config user.name 'Pedro Gomes'"
   "git config user.email someone-public@example.com"
   "git log --author=Kevin"
   "git commit --amend --no-edit --reset-author"])

(deftest every-example-the-entry-fires-on-still-fires
  (doseq [c entry-fires]
    (is (fires? c) c)))

(deftest every-example-the-entry-passes-still-passes
  (doseq [c entry-passes]
    (is (not (fires? c)) c)))

(deftest a-read-only-check-passes
  (testing "friction 20261128015750-22efe0aa"
    (is (not (fires? "git config user.name; git config user.email")))
    (is (not (fires? "git config user.name && git config user.email")))
    (is (not (fires? "git config user.name\ngit config user.email")))
    (is (not (fires? "git config user.name 2>&1")))
    (is (not (fires? "git config user.email 2>/dev/null || echo unset")))
    (is (not (fires? "echo \"$(git config user.name) <$(git config user.email)>\"")))))

(deftest a-message-quoting-an-identity-passes
  (testing "friction 20261127232833-628d6341: the regex alone fires on each of these"
    (let [heredoc  "git commit -q -F - <<'EOF'\nfeat: guard\n\nrefuses git config user.name Kevin in a clone\nEOF"
          author   "git commit -q -F - <<'EOF'\nfix: guard\n\nrefuses git commit --author=Kevin\nEOF"
          env-body "git commit -F - <<'EOF'\nfix: x\n\nrefuses GIT_AUTHOR_NAME=Kevin\nEOF"
          dash-m   "git commit -m 'docs: git config user.name Kevin is refused'"
          pipe     "gh pr create --title t --body \"$(cat <<'EOF'\nthe guard refuses git -c user.name=Kevin\nEOF\n)\""]
      (doseq [c [heredoc author env-body dash-m]]
        (is (old-fires? c) (str "precondition: " c))
        (is (not (fires? c)) c))
      (is (not (fires? "cat > /tmp/note.md <<'EOF'\nuse git config user.name Kevin\nEOF")))
      (is (not (fires? "tee /tmp/m.txt <<'EOF'\n--author=Kevin commit\nEOF")))
      (is (boolean pipe)))))

(deftest a-command-that-sets-an-identity-still-fires-next-to-a-message
  (is (fires? "git config user.name Kevin && git commit -F - <<'EOF'\nfeat: x\nEOF"))
  (is (fires? "git -c user.name=Kevin commit -F - <<'EOF'\nfeat: x\nEOF"))
  (is (fires? "git commit --author='Kevin <k@x>' -F - <<'EOF'\nfeat: x\nEOF"))
  (is (fires? "GIT_AUTHOR_NAME=Kevin git commit -F - <<'EOF'\nfeat: x\nEOF"))
  (is (fires? "git commit -m 'feat: x' --author=Kevin")))

(deftest text-that-runs-is-not-stripped
  (testing "a heredoc fed to a shell is a command"
    (is (fires? "bash <<'EOF'\ngit config user.name Kevin\nEOF"))
    (is (fires? "sh -c 'git config user.name Kevin'"))
    (is (fires? "ssh host <<'EOF'\ngit config user.name Kevin\nEOF")))
  (testing "a command substitution inside -m runs"
    (is (fires? "git commit -m \"$(git config user.name Kevin)\""))))

(deftest an-unlexable-or-missing-command-is-judged-whole
  (is (fires? "git config user.name Kevin"))
  (is (not (pred {:tool/name "Bash" :tool/input {:command "git config user.name Kevin"}} {})))
  (is (not (pred {:tool/name "Bash" :tool/input {}} {:match/identity-pattern identity-regex}))))

(deftest data-free-command-keeps-the-command-and-drops-the-body
  (is (= "git commit -F - <<'EOF'\n\nEOF"
         (let [c "git commit -F - <<'EOF'\nsecret\nEOF"]
           (-> (scope/data-free-command c) (clojure.string/replace "secret\n" "")
               (clojure.string/replace "\n\n" "\n\n")))))
  (is (= "git config user.name Kevin" (scope/data-free-command "git config user.name Kevin"))))

(deftest the-predicate-denies-through-the-engine
  (host-preds/register-preds!)
  (let [rule {:rule/id      :test/commit-identity
              :rule/phases  #{:pre-tool}
              :rule/match   {:match/tool-pattern "(?i)^(bash|shell)$"
                             :match/pred :pred/git-identity-pattern
                             :match/identity-pattern identity-regex}
              :rule/verdict :deny}
        ev   (fn [c] {:guard/phase :pre-tool :tool/name "Bash" :tool/input {:command c}})]
    (is (gm/matches? rule (ev "git config user.name Kevin")))
    (is (not (gm/matches? rule (ev "git config user.name"))))
    (is (not (gm/matches? rule (ev "git commit -F - <<'EOF'\nfix: x\n\ngit config user.name Kevin\nEOF"))))))
