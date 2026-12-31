;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.branch-lifecycle-test
  "Branch lifecycle: detection is pure and tested as data; judging is tested
   end-to-end against a THROWAWAY git repository created and deleted per test,
   never a live checkout."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.test.check.generators :as gen]
            [hive-knowledge.guard.branch-lifecycle :as bl]
            [hive-guard.core.engine :as engine]
            [hive-guard.core.match :as gm]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-knowledge.guard.ling-owned :as ling-owned])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

;;; --- throwaway repository --------------------------------------------------

(def ^:dynamic *repo* nil)

(defn- sh! [dir & args]
  (let [{:keys [exit err out]} (apply sh/sh (concat args [:dir dir]))]
    (when-not (zero? exit)
      (throw (ex-info (str "command failed: " (str/join " " args)) {:err err})))
    out))

(defn- git! [& args] (apply sh! *repo* "git" args))

(defn- delete-tree! [f]
  (let [f (io/file f)]
    (when (.isDirectory f) (run! delete-tree! (.listFiles f)))
    (io/delete-file f true)))

(defn- commit! [file text]
  (spit (io/file *repo* file) text)
  (git! "add" file)
  (git! "-c" "user.name=t" "-c" "user.email=t@t" "commit" "-q" "-m" file))

(use-fixtures :each
  (fn [t]
    (let [dir (str (Files/createTempDirectory "bl-test" (make-array FileAttribute 0)))]
      (try
        (binding [*repo* dir]
          (git! "init" "-q" "-b" "main")
          (commit! "a.txt" "a")
          (t))
        (finally
          (delete-tree! dir))))))

(defn- pre-tool [sid cmd]
  {:guard/phase :pre-tool :guard/harness :claude-code :session/id sid
   :cwd *repo* :tool/name "Bash" :tool/input {:command cmd}})

(defn- stop [sid]
  {:guard/phase :stop :guard/harness :claude-code :session/id sid :cwd *repo*})

;;; --- detection (pure) ------------------------------------------------------

(deftest creating-segments
  (testing "every spelling of branch or worktree creation"
    (doseq [cmd ["git checkout -b feat/x" "git checkout -B feat/x" "git switch -c fix/y"
                 "git switch --create y" "git worktree add ../wt -b z" "git branch feat/q"
                 "git -C /tmp/r branch feat/q" "git checkout --orphan o"]]
      (is (bl/creating-segment? (first (gm/command-segments cmd))) cmd)))
  (testing "reading, deleting and switching to an existing branch create nothing"
    (doseq [cmd ["git branch" "git branch -a" "git branch -d x" "git branch -D x"
                 "git branch --merged main" "git checkout main" "git switch main"
                 "git worktree list" "git worktree remove ../wt" "git status"]]
      (is (not (bl/creating-segment? (first (gm/command-segments cmd)))) cmd))))

(deftest creation-dirs-follows-cd-and-dash-C
  (let [ev (fn [cmd] {:guard/phase :pre-tool :cwd "/base" :tool/name "Bash"
                      :tool/input {:command cmd}})]
    (is (= ["/base"] (bl/creation-dirs (ev "git checkout -b x"))))
    (is (= ["/other"] (bl/creation-dirs (ev "cd /other && git switch -c x"))))
    (is (= ["/base/sub"] (bl/creation-dirs (ev "git -C sub worktree add ../w"))))
    (is (= [] (bl/creation-dirs (ev "echo 'git checkout -b x'")))
        "a quoted mention is one token and creates nothing")
    (is (= ["/base"] (bl/creation-dirs {:guard/phase :pre-tool :cwd "/base"
                                        :tool/name "EnterWorktree" :tool/input {:name "w"}})))))

(deftrifecta creation-hints-contract
  hive-knowledge.guard.branch-lifecycle/creation-hints
  {:golden-path "test/golden/guard/branch-lifecycle-creation-hints.edn"
   :apply?      true
   :cases       {:checkout-b  [{:tool/name "Bash" :tool/input {:command "git checkout -b feat/x"}}]
                 :worktree    [{:tool/name "Bash" :tool/input {:command "git worktree add ../wt -b z"}}]
                 :plain-branch [{:tool/name "Bash" :tool/input {:command "git branch feat/q"}}]
                 :no-create   [{:tool/name "Bash" :tool/input {:command "git status"}}]
                 :enter-named [{:tool/name "EnterWorktree" :tool/input {:name "fix"}}]
                 :enter-blank [{:tool/name "EnterWorktree" :tool/input {}}]
                 :nil-input   [{:tool/name "Bash" :tool/input {}}]}
   ;; Commands that reach the creating branches, not arbitrary strings.
   :gen         (gen/fmap vector
                          (gen/fmap (fn [[tool cmd]]
                                      {:tool/name tool :tool/input (if (= tool "EnterWorktree")
                                                                     {:name cmd} {:command cmd})})
                                    (gen/tuple (gen/elements ["Bash" "EnterWorktree"])
                                               (gen/elements ["git checkout -b a" "git switch -c b"
                                                              "git branch c" "git worktree add ../w"
                                                              "git status" "git push" "x"]))))
   :pred        (fn [{:keys [names any?]}]
                  (and (set? names) (every? string? names) (boolean? any?)))
   :num-tests   200
   :mutations   [["always-any"     (fn [e] (assoc (bl/creation-hints e) :any? true))]
                 ["drops-worktree" (fn [e] (update (bl/creation-hints e) :names
                                                   #(into #{} (remove (fn [n] (str/starts-with? n "worktree-")) %))))]]})

;;; --- judging (throwaway repo) ----------------------------------------------

(deftest lifecycle-unmerged-then-merged-then-deleted
  (let [sid (str (random-uuid))]
    (try
      (bl/enrich (pre-tool sid "git checkout -b feat/x"))
      (git! "checkout" "-q" "-b" "feat/x")
      (commit! "b.txt" "b")

      (testing "an unmerged branch the session created is unfinished"
        (let [recs (:git/unfinished-branches (bl/enrich (stop sid)))]
          (is (= [["feat/x" :unmerged "1"]] (mapv (juxt :branch :state :ahead) recs)))))

      (git! "checkout" "-q" "main")
      (git! "merge" "-q" "--ff-only" "feat/x")

      (testing "merged but not deleted is still unfinished"
        (let [[r] (:git/unfinished-branches (bl/enrich (stop sid)))]
          (is (= :merged-not-deleted (:state r)))
          (is (= "refs/heads/main" (:merged-into r)))))

      (git! "branch" "-d" "feat/x")

      (testing "merged and deleted is finished"
        (is (nil? (:git/unfinished-branches (bl/enrich (stop sid))))))
      (finally (bl/forget! sid)))))

(deftest pre-existing-branches-are-not-the-sessions
  (let [sid (str (random-uuid))]
    (try
      (git! "branch" "someone-elses")
      (bl/enrich (pre-tool sid "git switch -c mine"))
      (git! "switch" "-q" "-c" "mine")
      (is (= ["mine"] (mapv :branch (:git/unfinished-branches (bl/enrich (stop sid))))))
      (finally (bl/forget! sid)))))

(deftest hive-keep-exempts-with-a-reason
  (let [sid (str (random-uuid))]
    (try
      (bl/enrich (pre-tool sid "git checkout -b review/pr"))
      (git! "checkout" "-q" "-b" "review/pr")
      (commit! "c.txt" "c")
      (git! "config" "branch.review/pr.hive-keep" "PR #12 awaiting human review")
      (is (nil? (:git/unfinished-branches (bl/enrich (stop sid)))))
      (finally (bl/forget! sid)))))

(deftest hive-wait-marks-a-branch-in-flight
  (testing "friction 20261103113456-19a9e2da: a PR waiting on CI, or a branch a live worker holds, does not block Stop"
    (let [sid (str (random-uuid))]
      (try
        (bl/enrich (pre-tool sid "git checkout -b fix/ci-wait"))
        (git! "checkout" "-q" "-b" "fix/ci-wait")
        (commit! "w.txt" "w")
        (testing "unmarked, the unmerged branch blocks and the refusal names the in-flight marker"
          (let [ev (bl/enrich (stop sid))]
            (is (= ["fix/ci-wait"] (mapv :branch (:git/unfinished-branches ev))))
            (is (str/includes? (:git/unfinished-summary ev) "hive-wait"))
            (is (str/includes? (:git/unfinished-summary ev) "do not merge or delete it"))))
        (git! "config" (str "branch.fix/ci-wait." bl/wait-key) "PR #9 waiting on CI run 412")
        (testing "marked in flight, Stop is not refused"
          (is (nil? (:git/unfinished-branches (bl/enrich (stop sid))))))
        (git! "config" "--unset" (str "branch.fix/ci-wait." bl/wait-key))
        (testing "the wait ends when the marker is unset"
          (is (= ["fix/ci-wait"] (mapv :branch (:git/unfinished-branches (bl/enrich (stop sid)))))))
        (finally (bl/forget! sid))))))

(deftest worktree-branch-and-dirty-state
  (let [sid (str (random-uuid))
        wt  (str *repo* "-wt")]
    (try
      (bl/enrich (pre-tool sid (str "git worktree add -b feat/wt " wt)))
      (git! "worktree" "add" "-q" "-b" "feat/wt" wt)
      (spit (io/file wt "dirty.txt") "x")
      (let [[r] (:git/unfinished-branches (bl/enrich (stop sid)))]
        (is (= "feat/wt" (:branch r)))
        (is (= :in-flight (:state r))
            "no commits yet and a live worktree: in flight, not merged")
        (is (nil? (:merged-into r)))
        (is (some? (:worktree r)))
        (is (true? (:dirty? r)))
        (is (str/includes? (bl/summary [r]) "in flight"))
        (is (str/includes? (bl/summary [r]) "UNCOMMITTED")))
      (sh! wt "git" "add" "dirty.txt")
      (sh! wt "git" "-c" "user.name=t" "-c" "user.email=t@t" "commit" "-q" "-m" "d")
      (git! "merge" "-q" "--ff-only" "feat/wt")
      (testing "once it has a commit and is merged, it is merged-not-deleted"
        (is (= [:merged-not-deleted]
               (mapv :state (:git/unfinished-branches (bl/enrich (stop sid)))))))
      (finally
        (bl/forget! sid)
        (delete-tree! wt)))))

(deftest branches-other-sessions-create-meanwhile-are-not-blamed
  (let [sid (str (random-uuid))]
    (try
      (bl/enrich (pre-tool sid "git switch -c mine"))
      (git! "branch" "a-lings-branch")
      (git! "switch" "-q" "-c" "mine")
      (git! "branch" "another-sessions-branch")
      (is (= ["mine"] (mapv :branch (:git/unfinished-branches (bl/enrich (stop sid))))))
      (finally (bl/forget! sid)))))

(deftest a-creation-settles-only-once-its-branch-exists
  (let [sid (str (random-uuid))]
    (try
      (bl/enrich (pre-tool sid "git checkout -b later"))
      (testing "a parallel call before the branch exists leaves it pending"
        (bl/enrich (pre-tool sid "git status"))
        (is (nil? (:git/unfinished-branches (bl/enrich (stop sid))))))
      (git! "checkout" "-q" "-b" "later")
      (is (= ["later"] (mapv :branch (:git/unfinished-branches (bl/enrich (stop sid))))))
      (finally (bl/forget! sid)))))

(deftest enter-worktree-is-attributed-by-its-worktree
  (let [sid (str (random-uuid))
        wt  (str *repo* "/.claude/worktrees/w1")]
    (try
      (bl/enrich {:guard/phase :pre-tool :guard/harness :claude-code :session/id sid
                  :cwd *repo* :tool/name "EnterWorktree" :tool/input {:name "w1"}})
      (git! "worktree" "add" "-q" "-b" "some-tool-chosen-name" wt)
      (git! "branch" "unrelated")
      (is (= ["some-tool-chosen-name"]
             (mapv :branch (:git/unfinished-branches (bl/enrich (stop sid))))))
      (finally
        (bl/forget! sid)
        (delete-tree! wt)))))

(deftest a-session-that-never-branched-is-left-alone
  (git! "branch" "old-feature")
  (is (= (stop "never-branched") (bl/enrich (stop "never-branched")))))

(defn- enter-unnamed [sid]
  {:guard/phase :pre-tool :guard/harness :claude-code :session/id sid
   :cwd *repo* :tool/name "EnterWorktree" :tool/input {}})

(deftest an-unnamed-creation-never-claims-a-co-tenants-worktree-at-stop
  (let [sid   (str (random-uuid))
        other (str *repo* "/.claude/worktrees/co-tenant")]
    (try
      (bl/enrich (enter-unnamed sid))
      (git! "worktree" "add" "-q" "-b" "worktree-co-tenant" other)
      (testing "stopping with no cwd known: an unnamed creation claims nothing"
        (is (nil? (:git/unfinished-branches (bl/enrich (dissoc (stop sid) :cwd))))))
      (testing "stopping from the repo root: the co-tenant's worktree is not this session's"
        (is (nil? (:git/unfinished-branches (bl/enrich (stop sid))))))
      (finally
        (bl/forget! sid)
        (delete-tree! other)))))

(deftest an-unnamed-creation-claims-only-the-worktree-the-session-stops-in
  (let [sid   (str (random-uuid))
        mine  (str *repo* "/.claude/worktrees/mine")
        other (str *repo* "/.claude/worktrees/co-tenant")]
    (try
      (bl/enrich (enter-unnamed sid))
      (git! "worktree" "add" "-q" "-b" "worktree-mine" mine)
      (git! "worktree" "add" "-q" "-b" "worktree-co-tenant" other)
      (is (= ["worktree-mine"]
             (mapv :branch (:git/unfinished-branches
                            (bl/enrich (assoc (stop sid) :cwd mine))))))
      (finally
        (bl/forget! sid)
        (delete-tree! mine)
        (delete-tree! other)))))

(deftest a-branch-a-live-ling-works-in-is-the-lings
  (let [sid (str (random-uuid))
        wt  (str *repo* "-ling")]
    (try
      (bl/enrich (pre-tool sid (str "git worktree add -b ling/task " wt)))
      (git! "worktree" "add" "-q" "-b" "ling/task" wt)
      (testing "while a live ling's cwd is inside the worktree, Stop does not ask for it"
        (binding [ling-owned/*live-ling-cwds* (constantly #{(str wt "/src")})]
          (is (nil? (:git/unfinished-branches (bl/enrich (stop sid)))))))
      (testing "once no live ling is there, the branch is the session's again"
        (binding [ling-owned/*live-ling-cwds* (constantly #{})]
          (is (= ["ling/task"] (mapv :branch (:git/unfinished-branches (bl/enrich (stop sid))))))))
      (testing "an unreadable registry keeps the branch the session's"
        (binding [ling-owned/*live-ling-cwds* (constantly nil)]
          (is (= ["ling/task"] (mapv :branch (:git/unfinished-branches (bl/enrich (stop sid))))))))
      (finally
        (bl/forget! sid)
        (delete-tree! wt)))))

(deftest ling-owned-compares-by-path-segment
  (is (true? (ling-owned/owned? "/r/wt/a" ["/r/wt/a"])))
  (is (true? (ling-owned/owned? "/r/wt/a/" ["/r/wt/a/src/x"])))
  (is (false? (ling-owned/owned? "/r/wt/a" ["/r/wt/a2"])))
  (is (false? (ling-owned/owned? nil ["/r"])))
  (is (false? (ling-owned/owned? "/r/wt/a" [])))
  (is (= [{:worktree "/x"} {:branch "b"}]
         (ling-owned/remove-owned [{:worktree "/x"} {:worktree "/r/wt/a"} {:branch "b"}] #{"/r/wt/a"}))))

;;; --- rule integration ------------------------------------------------------

(deftest stop-rule-denies-with-the-branches-named
  (let [rule {:rule/id :guard/test-unfinished :rule/phases #{:stop}
              :rule/match {:match/pred :pred/unfinished-branches}
              :rule/verdict :deny :rule/reason "finish your branches"
              :rule/detail :git/unfinished-summary}
        ev   (assoc (stop "s") :git/unfinished-branches [{:branch "b"}]
                    :git/unfinished-summary "  - repo :: b")
        d    (engine/decide [rule] ev)]
    (is (= :deny (:guard/verdict d)))
    (is (str/includes? (:guard/reason d) "finish your branches"))
    (is (str/includes? (:guard/reason d) "repo :: b"))
    (is (= :allow (:guard/verdict (engine/decide [rule] (stop "s")))))))
