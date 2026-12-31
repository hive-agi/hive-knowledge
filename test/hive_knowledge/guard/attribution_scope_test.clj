;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.attribution-scope-test
  "What the attribution guard judges: commit messages, tag messages and PR or
   issue bodies, never an arbitrary file a shell command writes.

   Friction 20261017201418-2cf74907: a heredoc writing a ling brief that said
   `the claude session that spawned you` was refused as AI attribution, and
   the refusal named neither the phrase nor the commit it thought it judged.

   Every file read goes through the `:read-file` port, so a test hands it a map
   and touches no disk."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-guard.core.engine :as engine]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.attribution :as at]
            [hive-knowledge.guard.attribution-scope :as scope]
            [hive-test.trifecta :refer [deftrifecta]]))

(defn- ports
  "A `:read-file` port over the map `files` (absolute path -> content)."
  ([] (ports {}))
  ([files] {:read-file (fn [path] (get files path))}))

(defn- bash
  ([command] (bash command nil))
  ([command cwd]
   {:guard/phase   :pre-tool
    :guard/harness :mcp
    :tool/name     "Bash"
    :tool/input    (cond-> {:command command}
                     cwd (assoc :working_directory cwd))}))

(defn- judged?
  ([event] (judged? (ports) event))
  ([ports event] ((scope/make-pred ports) event {})))

(def trailer "Co-Authored-By: Claude Opus 5.5 <noreply@anthropic.com>")

(def brief-line "Coordinator: the claude session that spawned you (your `parent`)")

(def ^:private git-flag-spec
  {:short {\m :text \F :file}
   :long  {"message" :text "file" :file "trailer" :text}})

(deftrifecta flag-values-contract
  hive-knowledge.guard.attribution-scope/flag-values
  {:golden-path "test/golden/guard/attribution-scope-flag-values.edn"
   :apply?      true
   :cases       {:short-space   [["-m" "msg"] git-flag-spec]
                 :short-joined  [["-mmsg"] git-flag-spec]
                 :short-packed  [["-am" "msg"] git-flag-spec]
                 :long-space    [["--message" "msg"] git-flag-spec]
                 :long-eq       [["--message=msg"] git-flag-spec]
                 :pathspec-stop [["-m" "a" "--" "-m" "b"] git-flag-spec]
                 :unknown       [["-x" "v"] git-flag-spec]
                 :trailing      [["-m"] git-flag-spec]
                 :empty         [[] git-flag-spec]}
   ;; tokens that reach every spelling: joined/packed short, long with and
   ;; without '=', the '--' pathspec stop.
   :gen         (gen/tuple (gen/vector (gen/elements ["-m" "-F" "-mmsg" "-am" "--message"
                                                      "--message=v" "--file" "--trailer" "-x"
                                                      "--" "plain" "v"]) 0 5)
                           (gen/return git-flag-spec))
   :pred        (fn [triples]
                  (and (vector? triples)
                       (every? (fn [[flag kind _value]]
                                 (and (string? flag) (#{:text :file} kind)))
                               triples)))
   :num-tests   200
   ;; mutation facet: the subjects are the same args through mutants, so the
   ;; golden's identical short-spelling cases are fine; the distinguishing
   ;; cases are long-eq / pathspec-stop / unknown / trailing.
   :mutations   [["past-pathspec" (fn [args spec]
                                    (let [xs (scope/flag-values args spec)]
                                      (if (some #(= "--" %) args)
                                        (conj xs ["-m" :text "after"])
                                        xs)))]
                 ["drops-long-eq" (fn [args spec]
                                    (vec (remove #(str/includes? (first %) "=")
                                                 (scope/flag-values args spec))))]]})

;; ── the friction ────────────────────────────────────────────────────────────

(deftest a-heredoc-writing-a-brief-is-not-a-commit
  (let [cmd (str "mkdir -p ~/.local/share/hive/briefs && "
                 "cat > ~/.local/share/hive/briefs/fx-w3.md <<'EOF'\n"
                 "# Brief fx-w3\n\n" brief-line "\n\nDo the work.\nEOF")]
    (testing "the line is plain prose to the grammar since friction 20261214104800-1cd90866"
      (is (nil? (at/attribution brief-line))))
    (testing "and no commit or PR body carries it, so the guard does not judge it either"
      (is (not (judged? (bash cmd))))
      (is (nil? (scope/finding (ports) (bash cmd)))))))

(deftest text-outside-a-commit-is-never-judged
  (is (not (judged? (bash (str "echo '" trailer "'")))))
  (is (not (judged? (bash (str "printf '%s\\n' '" trailer "' > notes.txt")))))
  (testing "a brief written in the same command as a clean commit"
    (is (not (judged? (bash (str "cat > brief.md <<'EOF'\n" brief-line "\nEOF\n"
                                 "git commit -m 'docs: add brief'")))))))

;; ── true positives kept ─────────────────────────────────────────────────────

(deftest a-commit-message-carrying-attribution-is-judged
  (testing "-m, every spelling"
    (is (judged? (bash (str "git commit -m 'feat: x' -m '" trailer "'"))))
    (is (judged? (bash (str "git commit -am \"feat: x\n\n" trailer "\""))))
    (is (judged? (bash (str "git -C /repo commit --message='" trailer "'"))))
    (is (judged? (bash (str "git commit --message \"Generated with Claude Code\"")))))
  (testing "-m \"$(cat <<'EOF' ... EOF)\""
    (is (judged? (bash (str "git commit -m \"$(cat <<'EOF'\nfeat: x\n\n" trailer "\nEOF\n)\"")))))
  (testing "-F - from a heredoc, and from a pipe"
    (is (judged? (bash (str "git commit -q -F - <<'EOF'\nfeat: x\n\n" trailer "\nEOF"))))
    (is (judged? (bash (str "printf 'feat: x\\n\\n" trailer "' | git commit -F -")))))
  (testing "a tag message"
    (is (judged? (bash (str "git tag -a v1 -m '" trailer "'")))))
  (testing "a clean message passes"
    (is (not (judged? (bash "git commit -m 'feat(video): render a scene deck'"))))))

(deftest a-message-file-is-read-through-the-port
  (let [files {"/repo/msg.txt" (str "feat: x\n\n" trailer "\n")}]
    (testing "git commit -F file, relative to the command's directory"
      (is (judged? (ports files) (bash "git commit -F msg.txt" "/repo")))
      (is (judged? (ports files) (bash "git commit --file=/repo/msg.txt"))))
    (testing "a file the port does not hold is not judged"
      (is (not (judged? (ports files) (bash "git commit -F other.txt" "/repo")))))
    (testing "a file the same command writes is judged from the heredoc that writes it"
      (is (judged? (bash (str "cat > /tmp/m.txt <<'EOF'\nfeat: x\n\n" trailer
                              "\nEOF\ngit commit -F /tmp/m.txt")))))))

(deftest a-pr-or-issue-body-is-judged
  (let [files {"/repo/body.md" (str "## What\n\n" at/robot
                                    " Generated with [Claude Code](https://claude.com/claude-code)\n")}]
    (is (judged? (bash (str "gh pr create --title t --body \"$(cat <<'EOF'\n## Why\n\n"
                            at/robot " Generated with Claude Code\nEOF\n)\""))))
    (is (judged? (ports files) (bash "gh pr create --body-file body.md" "/repo")))
    (is (judged? (bash (str "gh issue create -t bug -b '" trailer "'"))))
    (is (judged? (bash (str "tea pr create --title t --description '" trailer "'"))))
    (is (not (judged? (bash "gh pr create --title 'fix: x' --body 'plain body'"))))
    (is (not (judged? (bash "gh pr view 12"))))))

(deftest the-hive-git-tool-message-is-judged
  (let [git (fn [input] {:guard/phase :pre-tool :guard/harness :mcp
                         :tool/name "mcp__hive__git" :tool/input input})]
    (is (judged? (git {:command "commit" :message (str "feat: x\n\n" trailer)})))
    (is (judged? (git {:command "batch-commit"
                       :operations [{:message "feat: a"} {:message (str "feat: b\n\n" trailer)}]})))
    (is (not (judged? (git {:command "commit" :message "feat: x"}))))
    (is (not (judged? (git {:command "status"}))))))

;; ── the refusal names what it judged ────────────────────────────────────────

(deftest the-finding-names-the-span-and-the-target
  (let [f (scope/finding (ports) (bash (str "git commit -m 'feat: x' -m '" trailer "'")))]
    (is (= :marker+agent (:kind f)))
    (is (= "authored by claude" (:span f)))
    (is (str/includes? (:target f) "git commit"))
    (is (= trailer (:line f)))))

(deftest the-refusal-quotes-the-span-and-the-commit-it-judged
  (gm/register-builtin-preds!)
  (gm/register-pred! :pred/ai-attribution (scope/make-pred (ports)))
  (let [rule   {:rule/id      scope/rule-id
                :rule/phases  #{:pre-tool}
                :rule/match   {:match/tool ["Bash"] :match/pred :pred/ai-attribution}
                :rule/verdict :deny
                :rule/reason  "no AI attribution"}
        enrich (scope/make-enricher (ports))
        event  (enrich (bash (str "git commit -q -F - <<'EOF'\nfeat: x\n\n" trailer "\nEOF")))
        d      (engine/decide [rule] event)]
    (is (= :deny (:guard/verdict d)))
    (is (str/includes? (:guard/reason d) "`authored by claude`"))
    (is (str/includes? (:guard/reason d) "git commit"))
    (is (str/includes? (:guard/reason d) trailer))
    (testing "a clean event gets no detail"
      (is (nil? (get-in (enrich (bash "git commit -m 'feat: x'"))
                        [:guard/details scope/rule-id]))))))

;; ── the axiom's regex, judged over the same message texts ─────────────────
;; `:guard/no-ai-attribution` was a `:match/input-pattern` over the WHOLE tool
;; input, so it refused a brief or a README written through a heredoc. Its
;; regex now runs through `:pred/ai-attribution-pattern`, over the texts
;; `bodies` extracts and nothing else. Coverage must not shrink: every
;; alternative of the regex, written out below by hand rather than derived from
;; it, is denied inside every message channel, and allowed inside a brief.

(def axiom-regex
  "The regex of `:guard/no-ai-attribution` as the axiom entry
   20260704183422-5333b2fb carried it on 2026-10-17, byte for byte."
  (str "(?i)Co-?Authored-?By:\\s*\\W?(Claude|AI|Assistant|Anthropic|OpenAI|ChatGPT|GPT|Codex|Copilot|Gemini)"
       "|(Generated|Created|Written|Made|Built|Assisted|Powered) (with|by|using|via)\\W{0,3}"
       "(Claude|ChatGPT|Copilot|Codex|Gemini|an? AI\\b)"
       "|claude\\.ai/(code|chat|share)|claude\\.com/claude-code|Claude-Session:"
       "|noreply@anthropic\\.com|\\x{1F916}"))

(def regex-alternatives
  "One line per alternative of `axiom-regex`, every branch of every group."
  (vec
   (concat
    (for [co    ["Co-Authored-By" "CoAuthored-By" "Co-AuthoredBy" "CoAuthoredBy"]
          agent ["Claude" "AI" "Assistant" "Anthropic" "OpenAI" "ChatGPT" "GPT"
                 "Codex" "Copilot" "Gemini"]]
      (str co ": " agent))
    (for [verb  ["Generated" "Created" "Written" "Made" "Built" "Assisted" "Powered"]
          prep  ["with" "by" "using" "via"]
          agent ["Claude" "ChatGPT" "Copilot" "Codex" "Gemini" "an AI" "a AI"]]
      (str verb " " prep " " agent))
    ["see claude.ai/code/session_01XYZ" "see claude.ai/chat/abc" "see claude.ai/share/abc"
     "see https://claude.com/claude-code" "Claude-Session: 01XYZ"
     "Reviewed-by: x <noreply@anthropic.com>" (str at/robot " done")])))

(defn- channels
  "`line` inside each message channel: commit -m, commit -F - heredoc, PR body."
  [line]
  {"git commit -m"        (bash (str "git commit -m 'feat: x' -m '" line "'"))
   "git commit -F - <<EOF" (bash (str "git commit -q -F - <<'EOF'\nfeat: x\n\n" line "\nEOF"))
   "gh pr create --body"  (bash (str "gh pr create --title t --body '" line "'"))})

(defn- pattern-judged?
  ([event] (pattern-judged? event {:match/message-pattern axiom-regex}))
  ([event spec] ((scope/make-pattern-pred (ports)) event spec)))

(deftest the-alternatives-are-the-axiom-regex
  (is (= (+ (* 4 10) (* 7 4 7) 7) (count regex-alternatives)))
  (doseq [line regex-alternatives]
    (is (re-find (re-pattern axiom-regex) line) line)))

(deftest every-regex-alternative-in-a-message-is-denied
  (doseq [line regex-alternatives
          [channel event] (channels line)]
    (is (pattern-judged? event) (str channel ": " line))))

(deftest every-regex-alternative-in-a-brief-is-allowed
  (doseq [line regex-alternatives]
    (let [cmd (str "cat > ~/.local/share/hive/briefs/b.md <<'EOF'\n# Brief\n\n" line "\nEOF")]
      (is (not (pattern-judged? (bash cmd))) line)
      (is (not (pattern-judged? (bash (str cmd "\ngit commit -m 'docs: add brief'")))) line))))

(deftest the-grammar-agrees-with-every-regex-alternative
  (doseq [line regex-alternatives]
    (is (some? (at/attribution line)) line)))

(deftest the-axiom-regex-is-the-default-pattern
  (testing "a rule that names no pattern is judged by the axiom's regex"
    (is (= axiom-regex scope/axiom-pattern))
    (doseq [line regex-alternatives]
      (is (pattern-judged? (bash (str "git commit -m '" line "'")) {}) line)))
  (testing "the rule's own pattern is the one applied"
    (is (pattern-judged? (bash "git commit -m 'feat: ZZTOP'") {:match/message-pattern "ZZTOP"}))
    (is (not (pattern-judged? (bash (str "git commit -m '" trailer "'"))
                              {:match/message-pattern "ZZTOP"}))))
  (testing "a pattern that does not compile falls back to the axiom's regex"
    (is (pattern-judged? (bash (str "git commit -m '" trailer "'")) {:match/message-pattern "(("}))))

(deftest more-message-channels-are-read
  (testing "a commit trailer flag"
    (is (pattern-judged? (bash "git commit -m 'feat: x' --trailer 'Co-authored-by: Claude'")))
    (is (judged? (bash "git commit -m 'feat: x' --trailer 'Co-authored-by: Claude'"))))
  (testing "a body sent through gh api"
    (is (pattern-judged? (bash "gh api repos/o/r/pulls -f title=t -f 'body=Generated with Claude'")))
    (is (judged? (bash "gh api repos/o/r/issues --raw-field 'body=Co-Authored-By: Claude'"))))
  (testing "the hive git tool's message"
    (is (pattern-judged? {:tool/name "mcp__hive__git"
                          :tool/input {:command "commit" :message (str "feat: x\n\n" trailer)}}))))

(deftest the-pattern-finding-names-the-span-and-the-target
  (let [f (scope/pattern-finding (ports) axiom-regex
                                 (bash (str "git commit -m 'feat: x' -m '" trailer "'")))]
    (is (= :pattern (:kind f)))
    (is (= "Co-Authored-By: Claude" (:span f)))
    (is (str/includes? (:target f) "git commit -m"))
    (is (= trailer (:line f)))))

(deftest the-scoped-regex-rule-denies-through-the-engine
  ;; The replacement for the axiom's `:guard/no-ai-attribution`, as proposed.
  (gm/register-builtin-preds!)
  (gm/register-pred! :pred/ai-attribution-pattern (scope/make-pattern-pred (ports)))
  (let [rule   {:rule/id      :guard/no-ai-attribution
                :rule/phases  #{:pre-tool}
                :rule/match   {:match/tool ["Bash" "mcp__hive__bash" "mcp__hive__git"]
                               :match/pred :pred/ai-attribution-pattern
                               :match/message-pattern axiom-regex}
                :rule/verdict :deny
                :rule/reason  "no AI attribution"}
        enrich (scope/make-enricher (ports))
        decide (fn [command] (engine/decide [rule] (enrich (bash command))))]
    (let [d (decide "git commit -m 'feat: x' -m 'Built using Gemini'")]
      (is (= :deny (:guard/verdict d)))
      (is (str/includes? (:guard/reason d) "`Built using Gemini`")))
    (is (not= :deny (:guard/verdict (decide (str "cat > brief.md <<'EOF'\n" trailer "\nEOF")))))
    (is (not= :deny (:guard/verdict (decide "git commit -m 'feat(video): render a scene deck'"))))))

;; ── PR drafts, measured 2026-10-30 ─────────────────────────────────────────
;; One Bash call wrote a PR body through a heredoc and sent it with
;; `tea pr create --description "$(cat FILE)"`. Both rules let it through: the
;; flag value was judged as the literal `$(cat FILE)`, and the heredoc was
;; judged as nothing, since writing a file is not a commit.

(def ^:private pr-footer
  (str at/robot " Generated with [Claude Code](https://claude.com/claude-code)"))

(def ^:private kc-pr
  (str (System/getProperty "user.home") "/.claude/jobs/48946bec/tmp/kc-pr.md"))

(def ^:private measured-miss
  (str "cat > " kc-pr " <<'EOF'\n## Summary\n\nAdd the realm client.\n\n" pr-footer "\nEOF\n"
       "timeout 60 tea pr create --repo Org/keycloak-terraform --base main --head feat/x"
       " --title \"feat: realm client\" --description \"$(cat " kc-pr ")\""))

(deftest the-measured-miss-is-denied
  (testing "the exact call: heredoc to a draft, then --description \"$(cat draft)\""
    (is (judged? (bash measured-miss)))
    (is (pattern-judged? (bash measured-miss)))
    (is (some #(str/includes? (:target %) (str "--description $(cat " kc-pr ")"))
              (scope/bodies (ports) (bash measured-miss)))))
  (testing "the send alone, the draft written by an earlier call: read through the port"
    (let [send  (second (str/split measured-miss #"EOF\n" 3))
          files {kc-pr (str "## Summary\n\n" pr-footer "\n")}]
      (is (str/starts-with? send "timeout 60 tea pr create"))
      (is (judged? (ports files) (bash send)))
      (is ((scope/make-pattern-pred (ports files)) (bash send) {:match/message-pattern axiom-regex}))
      (testing "a clean draft passes"
        (is (not (judged? (ports {kc-pr "## Summary\n\nAdd the realm client.\n"}) (bash send)))))))
  (testing "the heredoc alone is judged, because the file it writes is a PR draft"
    (let [write (str "cat > " kc-pr " <<'EOF'\n## Summary\n\n" pr-footer "\nEOF")]
      (is (judged? (bash write)))
      (is (str/starts-with? (:target (scope/finding (ports) (bash write))) (str "draft " kc-pr))))))

(deftest a-command-substitution-is-judged-as-the-file-it-reads
  (let [files {"/repo/body.md" (str "## What\n\n" trailer "\n")
               "/repo/clean.md" "## What\n\nA fix.\n"}]
    (doseq [cmd ["gh pr create --title t --body \"$(cat body.md)\""
                 "gh pr edit 12 --body \"$(< body.md)\""
                 "tea pr edit 3 -d \"`cat body.md`\""
                 "git commit -m \"$(cat /repo/body.md)\""
                 "tea pulls create --description \"$(cat \"body.md\")\""]]
      (is (judged? (ports files) (bash cmd "/repo")) cmd))
    (is (not (judged? (ports files) (bash "gh pr create --title t --body \"$(cat clean.md)\"" "/repo"))))
    (testing "a substitution that reads no file, or a file the port does not hold"
      (is (not (judged? (ports files) (bash "gh pr create --body \"$(git log -1 --format=%B)\"" "/repo"))))
      (is (not (judged? (ports files) (bash "gh pr create --body \"$(cat other.md)\"" "/repo")))))))

(deftest forge-body-files-and-drafts-are-judged
  (let [files {"/repo/body.md" (str "## What\n\n" pr-footer "\n")}]
    (testing "tea --description-file, gh --body-file and -F"
      (is (judged? (ports files) (bash "tea pr create --title t --description-file body.md" "/repo")))
      (is (judged? (ports files) (bash "gh pr create --title t --body-file body.md" "/repo")))
      (is (judged? (ports files) (bash "gh pr edit 4 -F body.md" "/repo"))))
    (testing "a draft PR gets the same check as a ready one"
      (is (judged? (ports files) (bash "gh pr create --draft --title t --body-file body.md" "/repo")))
      (is (judged? (bash (str "tea pr create --draft --title t --description '" trailer "'"))))
      (is (judged? (bash (str "tea pr create --title 'WIP: t' --description '" trailer "'"))))
      (is (not (judged? (bash "tea pr create --draft --title t --description 'A fix.'")))))
    (testing "tea -D is --deadline, not a body"
      (is (not (judged? (bash "tea pr edit 3 -D 2026-11-01")))))))

(deftest draft-paths-are-named-by-their-tokens
  (doseq [p ["kc-pr.md" "/tmp/pr.md" "PR_BODY" "pr-body.txt" "pull-request.md" "mr.md"
             "commit-msg.txt" "/repo/.git/COMMIT_EDITMSG" "/repo/.git/MERGE_MSG"
             "/repo/.git/SQUASH_MSG" "/repo/.git/TAG_EDITMSG" "release-pr.markdown"]]
    (is (scope/draft-path? p) p))
  (doseq [p ["README.md" "brief.md" "/tmp/briefs/fx-w3.md" "notes.txt"
             "src/commit.clj" "pr.go" "prompt.md" "print.md" "docs/process.md" "pricing.md"]]
    (is (not (scope/draft-path? p)) p)))

(defn- file-tool [tool input]
  {:guard/phase :pre-tool :guard/harness :claude-code :tool/name tool :tool/input input})

(deftest a-file-tool-writing-a-draft-is-judged
  (testing "Write, Edit and MultiEdit of a draft"
    (is (judged? (file-tool "Write" {:file_path kc-pr :content (str "## Summary\n\n" pr-footer)})))
    (is (judged? (file-tool "Edit" {:file_path "/tmp/pr-body.md" :old_string "x" :new_string trailer})))
    (is (judged? (file-tool "MultiEdit" {:file_path "/repo/.git/COMMIT_EDITMSG"
                                         :edits [{:old_string "a" :new_string "b"}
                                                 {:old_string "c" :new_string trailer}]})))
    (is (pattern-judged? (file-tool "Write" {:file_path kc-pr :content pr-footer}))))
  (testing "a clean draft, and a non-draft that names an agent, pass"
    (is (not (judged? (file-tool "Write" {:file_path kc-pr :content "## Summary\n\nA fix.\n"}))))
    (is (not (judged? (file-tool "Write" {:file_path "/repo/README.md" :content pr-footer}))))
    (is (not (pattern-judged? (file-tool "Write" {:file_path "/repo/README.md" :content pr-footer}))))
    (is (not (judged? (file-tool "Edit" {:file_path "/repo/docs/brief.md" :old_string "x" :new_string trailer}))))))

(deftest a-shell-write-into-a-draft-is-judged
  (let [files {"/repo/a.md" (str "body\n\n" trailer)}]
    (is (judged? (bash (str "tee /tmp/pr.md <<'EOF'\n" trailer "\nEOF"))))
    (is (judged? (bash (str "printf '%s\\n' '" trailer "' | tee -a commit-msg.txt"))))
    (is (judged? (bash (str "echo '" trailer "' >> /tmp/PR_BODY"))))
    (is (judged? (ports files) (bash "cat a.md > pr-body.md" "/repo")))
    (is (not (judged? (bash (str "tee /tmp/brief.md <<'EOF'\n" trailer "\nEOF")))))
    (is (not (judged? (bash "cat > /tmp/pr.md <<'EOF'\n## Summary\n\nA fix.\nEOF"))))))

(deftest the-hive-git-ship-land-body-is-judged
  (let [git (fn [input] {:guard/phase :pre-tool :guard/harness :mcp
                         :tool/name "mcp__hive__git" :tool/input input})]
    (is (judged? (git {:command "ship land" :title "feat: x" :body (str "## Why\n\n" pr-footer)})))
    (is (judged? (git {:command "ship land" :title (str "feat: x " at/robot)})))
    (is (not (judged? (git {:command "ship land" :title "feat: x" :body "A fix."}))))))

(deftest the-widened-rules-deny-drafts-through-the-engine
  ;; The rule as the axiom entry carries it after this change: file tools in
  ;; the tool list.
  (gm/register-builtin-preds!)
  (gm/register-pred! :pred/ai-attribution (scope/make-pred (ports)))
  (gm/register-pred! :pred/ai-attribution-pattern (scope/make-pattern-pred (ports)))
  (let [tools  ["Bash" "mcp__hive__bash" "mcp__hive__git" "Write" "Edit" "MultiEdit"]
        rules  [{:rule/id      :guard/no-ai-attribution
                 :rule/phases  #{:pre-tool}
                 :rule/match   {:match/tool tools
                                :match/pred :pred/ai-attribution-pattern
                                :match/message-pattern axiom-regex}
                 :rule/verdict :deny
                 :rule/reason  "no AI attribution"}
                {:rule/id      scope/rule-id
                 :rule/phases  #{:pre-tool}
                 :rule/match   {:match/tool tools :match/pred :pred/ai-attribution}
                 :rule/verdict :deny
                 :rule/reason  "no AI attribution"}]
        enrich (scope/make-enricher (ports))
        decide (fn [event] (:guard/verdict (engine/decide rules (enrich event))))]
    (is (= :deny (decide (bash measured-miss))))
    (is (= :deny (decide (file-tool "Write" {:file_path kc-pr :content pr-footer}))))
    (is (not= :deny (decide (file-tool "Write" {:file_path "/repo/README.md" :content pr-footer}))))
    (is (not= :deny (decide (file-tool "Read" {:file_path kc-pr}))))))
