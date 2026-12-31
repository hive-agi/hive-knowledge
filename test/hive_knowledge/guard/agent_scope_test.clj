;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.agent-scope-test
  "Agent-scoped predicates. Directory judgement runs against a THROWAWAY git
   repository and a linked worktree of it, created and deleted per test."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-knowledge.guard.agent-scope :as as]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.memory-source :as ms]
            [hive-guard.core.examples :as gx]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(deftrifecta switch-dirs-contract
  hive-knowledge.guard.agent-scope/switch-dirs
  {:golden-path "test/golden/guard/agent-scope-switch-dirs.edn"
   :apply?      true
   :cases       {:plain        ["git switch -c feat/x" "/repo"]
                 :with-C       ["git -C /other switch main" "/repo"]
                 :after-cd     ["cd sub && git checkout b" "/repo"]
                 :not-a-switch ["git push" "/repo"]
                 :no-git       ["ls -la" "/repo"]
                 :nil-command  [nil "/repo"]}
   ;; (gen/tuple ...) already yields a 2-element arg vector; the outer
   ;; (gen/fmap vector ...) would wrap it in another vector and break apply.
   :gen         (gen/tuple (gen/elements ["git switch -c x" "git checkout b" "git push"
                                          "cd a && git switch c" "git -C /d switch e" "ls"])
                           (gen/elements ["/repo" "/a/b" nil]))
   :pred        (fn [hits] (and (vector? hits) (every? #(or (nil? %) (string? %)) hits)))
   :num-tests   100
   :mutations   [["every-git" (fn [cmd cwd]
                                (if (and cmd (clojure.string/includes? cmd "git")) [cwd] []))]
                 ["ignores-C" (fn [cmd cwd] (if (and cmd (clojure.string/includes? cmd "switch")) [cwd] []))]]})

;;; --- throwaway repository + linked worktree ---------------------------------

(def ^:dynamic *main* nil)
(def ^:dynamic *wt* nil)

(defn- sh! [dir & args]
  (let [{:keys [exit err out]} (apply sh/sh (concat args [:dir dir]))]
    (when-not (zero? exit)
      (throw (ex-info (str "command failed: " (str/join " " args)) {:err err})))
    out))

(defn- delete-tree! [f]
  (let [f (io/file f)]
    (when (.isDirectory f) (run! delete-tree! (.listFiles f)))
    (io/delete-file f true)))

(use-fixtures :each
  (fn [t]
    (let [root (str (Files/createTempDirectory "agent-scope" (make-array FileAttribute 0)))
          main (str (io/file root "repo"))
          wt   (str (io/file root "repo-wt"))]
      (try
        (.mkdirs (io/file main))
        (sh! main "git" "init" "-q" "-b" "main")
        (spit (io/file main "a.txt") "a")
        (sh! main "git" "add" "a.txt")
        (sh! main "git" "-c" "user.name=t" "-c" "user.email=t@t" "commit" "-q" "-m" "a")
        (sh! main "git" "worktree" "add" "-q" wt "-b" "fix/x")
        (.mkdirs (io/file main "src" "deep"))
        (binding [*main* main *wt* wt] (t))
        (finally (delete-tree! root))))))

(def ^:private allow "(?i)(coordinator|hivemind)(:.*)?")

(defn- bash [agent cwd cmd]
  (cond-> {:guard/phase :pre-tool :guard/harness :mcp :cwd cwd
           :tool/name "bash" :tool/input {:command cmd}}
    agent (assoc :agent/id agent)))

(defn- project-call [agent input]
  (cond-> {:guard/phase :pre-tool :guard/harness :mcp
           :tool/name "mcp__hive__project" :tool/input input}
    agent (assoc :agent/id agent)))

(def ^:private checkout-rule
  {:rule/match {:match/tool ["Bash" "bash"]
                :match/pred :pred/by-agent
                :match/and-pred :pred/git-switch-in-main-checkout
                :match/agent-allow-re allow}})

(def ^:private kanban-rule
  {:rule/match {:match/tool ["project"]
                :match/pred :pred/by-agent
                :match/and-pred :pred/input-kv
                :match/input-kv {:command ["kanban create" "kanban plan-to-kanban"]}
                :match/agent-allow-re allow}})

;;; --- who is judged -----------------------------------------------------------

(deftest judged-agent
  (is (as/judged-agent? {:agent/id "ling-7"} {:match/agent-allow-re allow}))
  (is (not (as/judged-agent? {:agent/id "coordinator:241994"} {:match/agent-allow-re allow})))
  (is (not (as/judged-agent? {:agent/id "hivemind"} {:match/agent-allow-re allow})))
  (testing "no agent id is a human or coordinator session"
    (is (not (as/judged-agent? {} {:match/agent-allow-re allow})))
    (is (not (as/judged-agent? {:agent/id "  "} {:match/agent-allow-re allow}))))
  (testing "no usable allow pattern judges nobody"
    (is (not (as/judged-agent? {:agent/id "ling-7"} {})))
    (is (not (as/judged-agent? {:agent/id "ling-7"} {:match/agent-allow-re "("})))))

;;; --- kanban create, scoped to a ling ------------------------------------------

(deftest kanban-create-by-ling
  (is (gm/matches? kanban-rule (project-call "ling-7" {:command "kanban create" :title "x"})))
  (is (gm/matches? kanban-rule (project-call "ling-7" {:command "kanban plan-to-kanban"})))
  (testing "reading or updating the board stays free"
    (is (not (gm/matches? kanban-rule (project-call "ling-7" {:command "kanban list"}))))
    (is (not (gm/matches? kanban-rule (project-call "ling-7" {:command "kanban update"})))))
  (testing "the coordinator and a human session create cards freely"
    (is (not (gm/matches? kanban-rule (project-call "coordinator:1" {:command "kanban create"}))))
    (is (not (gm/matches? kanban-rule (project-call nil {:command "kanban create"}))))))

(deftest by-agent-without-a-usable-inner-predicate-matches-nothing
  (let [ev (project-call "ling-7" {:command "kanban create"})
        spec (:rule/match kanban-rule)]
    (is (not (as/pred-by-agent ev (dissoc spec :match/and-pred))))
    (is (not (as/pred-by-agent ev (assoc spec :match/and-pred :pred/no-such-thing))))
    (is (not (as/pred-by-agent ev (assoc spec :match/and-pred :pred/by-agent))))))

;;; --- checkout / switch in a shared main checkout ------------------------------

(deftest switch-dirs-follows-cd-and-dash-C
  (is (= ["/r"] (as/switch-dirs "git checkout main" "/r")))
  (is (= ["/r/sub"] (as/switch-dirs "git -C sub switch -c x" "/r")))
  (is (= ["/w"] (as/switch-dirs "cd /w && git checkout -b y" "/r")))
  (is (= ["/r/a/b"] (as/switch-dirs "cd a; git -C b checkout z" "/r")))
  (testing "not a switch"
    (is (= [] (as/switch-dirs "git log --oneline checkout" "/r")))
    (is (= [] (as/switch-dirs "git worktree add ../x -b fix/x origin/staging" "/r")))
    (is (= [] (as/switch-dirs "echo 'git checkout main'" "/r")))))

(deftest main-checkout-vs-worktree
  (is (as/main-checkout? *main*))
  (is (as/main-checkout? (str (io/file *main* "src" "deep"))))
  (is (not (as/main-checkout? *wt*)))
  (is (not (as/main-checkout? nil)))
  (is (not (as/main-checkout? "/definitely/not/here/at/all"))))

(deftest a-ling-switching-the-main-checkout-is-matched
  (is (gm/matches? checkout-rule (bash "ling-7" *main* "git checkout -b feat/x")))
  (is (gm/matches? checkout-rule (bash "ling-7" *main* "git switch main")))
  (is (gm/matches? checkout-rule (bash "ling-7" *wt* (str "cd " *main* " && git checkout main"))))
  (is (gm/matches? checkout-rule (bash "ling-7" "/tmp" (str "git -C " *main* " checkout main")))))

(deftest a-ling-in-a-worktree-and-the-coordinator-stay-free
  (is (not (gm/matches? checkout-rule (bash "ling-7" *wt* "git checkout -b feat/y"))))
  (is (not (gm/matches? checkout-rule (bash "ling-7" *wt* "git checkout -- a.txt"))))
  (is (not (gm/matches? checkout-rule (bash "ling-7" *main* "git worktree add ../w -b feat/z"))))
  (is (not (gm/matches? checkout-rule (bash "ling-7" *main* "git status"))))
  (is (not (gm/matches? checkout-rule (bash "coordinator:9" *main* "git checkout main"))))
  (is (not (gm/matches? checkout-rule (bash nil *main* "git checkout main")))))

(deftest predicates-are-registered
  (is (contains? (gm/registered-preds) :pred/by-agent))
  (is (contains? (gm/registered-preds) :pred/by-worker-agent))
  (is (contains? (gm/registered-preds) :pred/git-switch-in-main-checkout)))

;;; --- a lead may convert its own plan, a worker may not -----------------------

(def ^:private lead-ok
  "The allow pattern a plan-to-kanban rule carries for a lead, full-matched
   against `:agent/id` by `:match/agent-lead-re`."
  "lead-[A-Za-z0-9_-]+")

(def ^:private lead-rule
  "The shape the split rules take: the worker deny keeps :pred/by-worker-agent
   over the same verb, and the lead rule names its lead pattern."
  {:rule/match {:match/tool ["project"]
                :match/pred :pred/by-worker-agent
                :match/and-pred :pred/input-kv
                :match/input-kv {:command ["kanban plan-to-kanban"]}
                :match/agent-allow-re allow
                :match/agent-lead-re lead-ok}})

(deftest a-lead-is-not-judged-a-worker
  (testing "a lead id full-matches the lead pattern, so the worker rule lets it through"
    (is (as/planning-lead? {:agent/id "lead-swarm-hierarchy"} {:match/agent-lead-re lead-ok}))
    (is (as/planning-lead? {:agent/id "lead-fun-v2"} {:match/agent-lead-re lead-ok})))
  (testing "a plain worker id does not"
    (is (not (as/planning-lead? {:agent/id "sh-lease"} {:match/agent-lead-re lead-ok})))
    (is (not (as/planning-lead? {:agent/id "ds-rev-domain13"} {:match/agent-lead-re lead-ok})))))

(deftest the-lead-pattern-is-total
  (testing "no lead pattern admits no lead: the deny stands for everyone"
    (is (not (as/planning-lead? {:agent/id "lead-x"} {})))
    (is (not (as/planning-lead? {:agent/id "lead-x"} {:match/agent-lead-re nil}))))
  (testing "an unparseable lead pattern admits no lead"
    (is (not (as/planning-lead? {:agent/id "lead-x"} {:match/agent-lead-re "("}))))
  (testing "no agent id admits no lead"
    (is (not (as/planning-lead? {} {:match/agent-lead-re lead-ok})))
    (is (not (as/planning-lead? {:agent/id "  "} {:match/agent-lead-re lead-ok}))))
  (testing ":match/agent-lead-re is FULL-matched, so a prefix is not enough"
    (is (not (as/planning-lead? {:agent/id "x-lead-y"} {:match/agent-lead-re lead-ok})))))

(deftest a-lead-converting-its-plan-is-not-matched-by-the-worker-rule
  (is (not (gm/matches? lead-rule (project-call "lead-swarm-hierarchy"
                                                  {:command "kanban plan-to-kanban" :plan_id "p"}))))
  (testing "a worker still cannot convert a plan"
    (is (gm/matches? lead-rule (project-call "sh-lease"
                                              {:command "kanban plan-to-kanban" :plan_id "p"}))))
  (testing "a lead is still refused bare kanban create: the lead allow is per verb"
    (is (gm/matches? kanban-rule (project-call "lead-swarm-hierarchy"
                                               {:command "kanban create" :title "x"}))))
  (testing "the coordinator stays free"
    (is (not (gm/matches? lead-rule (project-call "coordinator:381888cc"
                                                 {:command "kanban plan-to-kanban" :plan_id "p"}))))))

(deftest ling-markers-cannot-be-widened-into-the-allow-pattern
  ;; Why :match/agent-allow-re cannot name the leads: judged-agent? answers
  ;; true for a ling-marked event whatever its agent id says, and fails CLOSED
  ;; before the allow pattern is consulted. A rule that widened the pattern
  ;; would admit every ling or none, never exactly the leads.
  (is (as/judged-agent? {:agent/id "lead-swarm-hierarchy" :ling/depth 1}
                        {:match/agent-allow-re "(?i)lead-.*"}))
  (is (as/judged-agent? {:agent/id "sh-lease" :ling/credential? true}
                        {:match/agent-allow-re "(?i)lead-.*"})))

;;; --- the published rule block ------------------------------------------------

(defn- ling-hygiene-rules
  "The rule block of the ling-hygiene memory entry, read through the same
   parser the memory source uses."
  []
  (ms/parse-rules
   {:id      "20260930233616-517924c6"
    :content (str "```guard-rule\n"
                  (slurp (io/resource "hive_knowledge/guard/ling_hygiene_rules.edn"))
                  "\n```")}))

(deftest the-rule-block-parses-and-holds-its-own-examples
  (let [rules (ling-hygiene-rules)
        report (gx/audit rules)]
    (testing "the pair per tool spelling plus the two single-verb rules"
    ;; 4 pairs (project, kanban, multi single, multi batch) = 8, plus the DSL
    ;; rule and the shared-checkout rule = 10.
    (is (= 10 (count rules))))
    (is (= [] (:failed report)) (pr-str (remove #(= :ok (:status %)) (:results report))))
    (is (every? #(= :deny (:rule/verdict %)) rules))))

(deftest the-checkout-rule-refuses-a-ling-in-the-main-checkout-only
  (let [rule (first (filter #(= :guard/ling-no-switch-in-shared-checkout (:rule/id %))
                            (ling-hygiene-rules)))
        ev   (fn [agent cwd cmd]
               (gx/example->event rule (cond-> {:cwd cwd :tool/name "Bash"
                                                :tool/input {:command cmd}}
                                         agent (assoc :agent/id agent))))]
    (is (gx/fires? rule (ev "ling-7" *main* "git checkout -b feat/x")))
    (is (not (gx/fires? rule (ev "ling-7" *wt* "git checkout -b feat/x"))))
    (is (not (gx/fires? rule (ev "coordinator:3" *main* "git checkout -b feat/x"))))))
