;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.umbrella-worktree-test
  "`:pred/worktree-on-multi-project-root`. Every directory judgement runs
   against THROWAWAY trees: a fake HCR umbrella (`.git` dir, `.gitmodules`,
   a `:type :workspace` manifest), a module inside it (its own `.git` file, no
   `.gitmodules`), a leaf module inside it with ONE submodule of its own (the
   till-web / k8s-lab shape), a repo whose submodules are projects, and a plain
   repo. Created and deleted per test."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.string :as str]
            [hive-guard.core.examples :as gx]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.memory-source :as ms]
            [hive-knowledge.guard.pred.umbrella-worktree :as uw])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:private pred :pred/worktree-on-multi-project-root)

;;; --- throwaway trees ---------------------------------------------------------

(def ^:dynamic *root* nil)
(def ^:dynamic *umb* nil)
(def ^:dynamic *sub* nil)

(def ^:dynamic *leaf* nil)
(def ^:dynamic *multi* nil)
(def ^:dynamic *plain* nil)

(defn- delete-tree! [f]
  (let [f (io/file f)]
    (when (.isDirectory f) (run! delete-tree! (.listFiles f)))
    (io/delete-file f true)))

(defn- manifest!
  "Write `m` as the `.hive-project.edn` of `dir`, creating `dir`."
  [dir m]
  (.mkdirs (io/file dir))
  (spit (io/file dir ".hive-project.edn") (pr-str m)))

(defn- empty-umb-repo!
  "`dir` shaped like the HCR umbrella: a `.git` directory, a `.gitmodules`
   listing two plain submodules and the leaf module, and a `.hive-project.edn`
   that says `:type :workspace`."
  [dir]
  (let [d (io/file dir)]
    (.mkdirs (io/file d ".git"))
    (spit (io/file d ".gitmodules")
          (str "[submodule \"a\"]\n\tpath = a\n\turl = ../a.git\n"
               "[submodule \"b\"]\n\tpath = b\n\turl = ../b.git\n"
               "[submodule \"leaf\"]\n\tpath = leaf\n\turl = ../leaf.git\n"))
    (manifest! d {:project-id "umb" :type :workspace})))

(defn- linked-worktree!
  "`dir` with a `.git` FILE (as a linked worktree has) and no `.gitmodules`."
  [dir]
  (let [d (io/file dir)]
    (.mkdirs d)
    (spit (io/file d ".git") "gitdir: /elsewhere/.git/worktrees/x\n")))

(defn- leaf-module!
  "`dir` shaped like till-web or k8s-lab: its own `.git` directory, a project
   manifest (not a workspace) and ONE submodule, checked out, that carries no
   manifest of its own."
  [dir]
  (let [d (io/file dir)]
    (.mkdirs (io/file d ".git"))
    (spit (io/file d ".gitmodules")
          "[submodule \"design-tokens\"]\n\tpath = design-tokens\n\turl = ../design-tokens.git\n")
    (manifest! d {:project-id "leaf" :parent "umb"})
    (linked-worktree! (str (io/file d "design-tokens")))))

(defn- project-submodules-repo!
  "`dir` with no manifest of its own whose `.gitmodules` lists two submodules
   that carry a project manifest and one library that does not."
  [dir]
  (let [d (io/file dir)]
    (.mkdirs (io/file d ".git"))
    (spit (io/file d ".gitmodules")
          (str "[submodule \"p1\"]\n\tpath = p1\n"
               "[submodule \"p2\"]\n\tpath = svc/p2\n"
               "[submodule \"lib\"]\n\tpath = lib\n"))
    (manifest! (io/file d "p1") {:project-id "p1"})
    (manifest! (io/file d "svc" "p2") {:project-id "p2"})
    (.mkdirs (io/file d "lib"))))

(use-fixtures :each
  (fn [t]
    (let [root  (str (Files/createTempDirectory "umb-wt" (make-array FileAttribute 0)))
          umb   (str (io/file root "umb"))
          sub   (str (io/file root "umb" "mod"))
          leaf  (str (io/file root "umb" "leaf"))
          multi (str (io/file root "multi"))
          plain (str (io/file root "plain"))]
      (try
        (empty-umb-repo! umb)
        (linked-worktree! sub)
        (leaf-module! leaf)
        (project-submodules-repo! multi)
        (.mkdirs (io/file plain ".git"))
        (spit (io/file plain "a.txt") "a")
        (binding [*root* root *umb* umb *sub* sub *leaf* leaf *multi* multi *plain* plain]
          (t))
        (finally (delete-tree! root))))))

;;; --- events ----------------------------------------------------------------

(defn- bash
  ([cwd cmd] (bash cwd cmd nil))
  ([cwd cmd input-extra]
   (cond-> {:guard/phase :pre-tool :guard/harness :mcp :cwd cwd
            :tool/name "bash" :tool/input (merge {:command cmd} input-extra)})))

(defn- enter-worktree [cwd input]
  {:guard/phase :pre-tool :guard/harness :mcp :cwd cwd
   :tool/name "EnterWorktree" :tool/input input})

(defn- ship
  ([cwd cmd] (ship cwd cmd nil))
  ([cwd cmd input-extra]
   {:guard/phase :pre-tool :guard/harness :mcp :cwd cwd
    :tool/name "mcp__hive__git" :tool/input (merge {:command cmd} input-extra)}))

(defn- fires? [event] (gm/matches? {:rule/match {:match/pred pred}} event))

;;; --- the root reading -------------------------------------------------------

(deftest a-multi-project-root-is-recognised
  (testing "the HCR umbrella: .gitmodules plus a :type :workspace manifest"
    (is (uw/multi-project-root? *umb*))
    (is (= :workspace-manifest (:signal (uw/root-signal *umb*)))))
  (testing "a module of the umbrella is NOT a root: its own .git stops the walk"
    (is (not (uw/multi-project-root? (str (io/file *umb* "mod" "deep"))))))
  (testing "a linked worktree of an umbrella carries the same .gitmodules and
            manifest, with its submodules not checked out: still a root"
    (let [wt (str (io/file *root* "umb-wt"))]
      (linked-worktree! wt)
      (spit (io/file wt ".gitmodules") "[submodule \"a\"]\n\tpath = a\n")
      (manifest! wt {:project-id "umb" :type :workspace})
      (is (uw/multi-project-root? wt))))
  (testing "two or more checked-out submodules that are projects make a root
            without a workspace manifest"
    (is (= {:signal :project-submodules :submodules ["p1" "svc/p2"]}
           (select-keys (uw/root-signal *multi*) [:signal :submodules]))))
  (testing "a plain repository is not a root"
    (is (not (uw/multi-project-root? *plain*))))
  (testing "an empty .gitmodules is not a root, even under a workspace manifest"
    (let [d (str (io/file *root* "empty-modules"))]
      (.mkdirs (io/file d ".git"))
      (spit (io/file d ".gitmodules") "")
      (manifest! d {:project-id "e" :type :workspace})
      (is (not (uw/multi-project-root? d)))))
  (testing "an unreadable manifest counts as no manifest"
    (let [d (str (io/file *root* "bad-manifest"))]
      (.mkdirs (io/file d ".git"))
      (spit (io/file d ".gitmodules") "[submodule \"a\"]\n\tpath = a\n")
      (spit (io/file d ".hive-project.edn") "{:project-id")
      (is (not (uw/multi-project-root? d)))))
  (testing "total"
    (is (not (uw/multi-project-root? nil)))
    (is (not (uw/multi-project-root? "/definitely/not/here")))))

(deftest worktree-add-dirs-follow-cd-and-dash-C
  (is (= [*umb*] (uw/worktree-add-dirs "git worktree add ../x" *umb*)))
  (is (= [(str *umb* "/mod")] (uw/worktree-add-dirs "git -C mod worktree add ../y" *umb*)))
  (is (= ["/x/sub"] (uw/worktree-add-dirs "cd /x; git -C sub worktree add ../z" *plain*)))
  (testing "several -C compose, each relative to the one before"
    (is (= [(str *umb* "/leaf")]
           (uw/worktree-add-dirs "git -C umb -C leaf worktree add ../z" *root*)))
    (is (= ["/abs"] (uw/worktree-add-dirs "git -C rel -C /abs worktree add ../z" *plain*))))
  (testing "a leading ~ is the home directory, as a shell would read it"
    (is (= [(str (System/getProperty "user.home") "/x")]
           (uw/worktree-add-dirs "git -C ~/x worktree add ../z" *plain*))))
  (testing "a relative dir with no cwd cannot be resolved"
    (is (= [nil] (uw/worktree-add-dirs "git -C rel worktree add ../z" nil))))
  (testing "not a worktree add"
    (is (= [] (uw/worktree-add-dirs "git worktree list" *umb*)))
    (is (= [] (uw/worktree-add-dirs "git worktree remove ../x" *umb*)))
    (is (= [] (uw/worktree-add-dirs "echo 'git worktree add ../x'" *umb*)))))

;;; --- DENY: a worktree created on the root ------------------------------------

(deftest a-worktree-add-in-the-umbrella-is-refused
  (testing "plain"
    (is (fires? (bash *umb* "git worktree add ../x -b feat/x"))))
  (testing "git -C from elsewhere"
    (is (fires? (bash *root* (str "git -C " *umb* " worktree add ../x")))))
  (testing "after a cd"
    (is (fires? (bash *root* (str "cd " *umb* " && git worktree add ../x")))))
  (testing "via a linked worktree of the umbrella"
    (is (fires? (bash *umb* "git -C . worktree add ../x")))))

(deftest entering-a-worktree-from-the-umbrella-is-refused
  (is (fires? (enter-worktree *umb* {:name "wt01"})))
  (is (fires? (enter-worktree *umb* {})))
  (testing "from a module, whose own .git stops the walk: allowed"
    (is (not (fires? (enter-worktree (str (io/file *umb* "mod")) {}))))))

(deftest a-ship-worktree-enter-on-the-umbrella-is-refused
  (is (fires? (ship *umb* "ship worktree enter wt01")))
  (is (fires? (ship *root* "ship worktree add wt01" {:directory *umb*}))))

;;; --- ALLOW --------------------------------------------------------------

(deftest a-module-is-not-a-root
  (testing "worktree add in the module"
    (is (not (fires? (bash *root* (str "git -C " *sub* " worktree add ../x"))))))
  (testing "ship naming the module as repo"
    (is (not (fires? (ship *umb* "ship worktree enter wt01" {:repo "mod"}))))))

(deftest a-repository-that-merely-has-submodules-is-not-a-root
  (testing "one leaf submodule (the till-web and k8s-lab shape) is not a root"
    (is (nil? (uw/root-signal *leaf*))))
  (testing "one project submodule is not several"
    (let [d (str (io/file *root* "one-project"))]
      (.mkdirs (io/file d ".git"))
      (spit (io/file d ".gitmodules") "[submodule \"p\"]\n\tpath = p\n[submodule \"q\"]\n\tpath = q\n")
      (manifest! (io/file d "p") {:project-id "p"})
      (.mkdirs (io/file d "q"))
      (is (not (uw/multi-project-root? d)))))
  (testing "every route to a worktree of the leaf module passes"
    (is (not (fires? (bash *leaf* "git worktree add ../leaf-wt -b feat/x origin/staging"))))
    (is (not (fires? (bash *umb* (str "git -C " *leaf* " worktree add ../leaf-wt")))))
    (is (not (fires? (enter-worktree *leaf* {:name "x"}))))
    (is (not (fires? (ship *umb* "ship worktree add x" {:repo "leaf"}))))
    (is (not (fires? (ship *umb* "ship worktree add x" {:directory *leaf*}))))))

(deftest a-module-inside-the-umbrella-is-not-judged-as-the-umbrella-root
  "THE FALSIFIER for friction 20261116141045-692382aa part B, kept to API that
   exists with and without the fix (`multi-project-root?` and the predicate),
   so the two arms differ in ASSERTIONS, not in a missing var.

   A module of the umbrella answers with its OWN nearest `.git`, so a worktree
   created in it is not a worktree of the umbrella. Read from the fixed side
   this is the whole rule; read from the base it is exactly the bug: any
   `.gitmodules` anywhere above the cwd made the directory a root."
  (testing "the umbrella itself is still a multi-project root"
    (is (true? (uw/multi-project-root? *umb*))))
  (testing "a module carrying ONE submodule is not a root, so its own worktree passes"
    (is (false? (uw/multi-project-root? *leaf*)))
    (is (not (fires? (bash *leaf* "git worktree add ../leaf-wt -b feat/x origin/staging")))))
  (testing "the module form a refusal names passes for that module"
    (is (not (fires? (bash *umb* (str "git -C " *leaf* " worktree add ../leaf-wt"))))))
  (testing "a repo whose checked-out submodules ARE projects stays a root, so the
            fix narrows the rule without deleting it"
    (is (true? (uw/multi-project-root? *multi*)))))

(deftest the-dash-C-target-is-judged-not-the-session-cwd
  (testing "from the umbrella, -C onto a module passes"
    (is (not (fires? (bash *umb* (str "git -C " *leaf* " worktree add ../x"))))))
  (testing "from a module, -C onto the umbrella is refused"
    (is (fires? (bash *leaf* (str "git -C " *umb* " worktree add ../x")))))
  (testing "a relative -C resolves against the cwd"
    (is (not (fires? (bash *umb* "git -C leaf worktree add ../x"))))
    (is (fires? (bash *root* "git -C umb worktree add ../x"))))
  (testing "several -C compose as git composes them"
    (is (not (fires? (bash *root* "git -C umb -C leaf worktree add ../x"))))
    (is (fires? (bash *plain* (str "git -C " *root* " -C umb worktree add ../x")))))
  (testing "a relative ship directory resolves against the cwd"
    (is (fires? (ship *root* "ship worktree add x" {:directory "umb"})))
    (is (not (fires? (ship *root* "ship worktree add x" {:directory "umb/leaf"}))))))

(deftest a-plain-repository-is-not-a-root
  (is (not (fires? (bash *plain* "git worktree add ../x"))))
  (is (not (fires? (enter-worktree *plain* {:name "x"})))))

(deftest reading-commands-are-allowed
  (testing "worktree list"
    (is (not (fires? (bash *umb* "git worktree list")))))
  (testing "entering an existing worktree by path"
    (is (not (fires? (enter-worktree *umb* {:path (str (io/file *root* "umb-wt"))})))))
  (testing "a commit message that merely MENTIONS the command"
    (is (not (fires? (bash *umb* "git commit -m 'git worktree add ../x'")))))
  (testing "a missing cwd"
    (is (not (fires? (bash nil "git worktree add ../x"))))))

(deftest the-predicate-is-registered
  (is (contains? (gm/registered-preds) pred)))

;;; --- the published rule block ------------------------------------------------

(defn- published-rules
  "The rule block proposed for memory, read through the same parser the memory
   source uses."
  []
  (ms/parse-rules
   ;; citation ids must be shaped like a memory entry id: 14 digits, 8 hex
   {:id      "20261113140000-abad1dea"
    :content (str "```guard-rule\n"
                  (slurp (io/resource
                          "hive_knowledge/guard/pred/umbrella_worktree_rules.edn"))
                  "\n```")}))

(defn- bookstore-home!
  "A throwaway home directory under `root` holding the trees the published
   examples name under `~/PP`: the umbrella `bookstore` (a `.git` dir, a
   `.gitmodules`, a `:type :workspace` manifest) with three modules checked
   out: `auth-service` (a plain module), `till-web` (one leaf submodule) and
   `k8s-lab` (one vendored terraform submodule). Answers the home path."
  [root]
  (let [home (io/file root "home")
        umb  (io/file home "PP" "bookstore")
        k8s  (io/file umb "k8s-lab")]
    (.mkdirs (io/file umb ".git"))
    (spit (io/file umb ".gitmodules")
          (str "[submodule \"auth-service\"]\n\tpath = auth-service\n\turl = ../auth-service.git\n"
               "[submodule \"k8s-lab\"]\n\tpath = k8s-lab\n\turl = ../k8s-lab.git\n"
               "[submodule \"till-web\"]\n\tpath = till-web\n\turl = ../till-web.git\n"))
    (manifest! umb {:project-id "bookstore" :type :workspace})
    (linked-worktree! (str (io/file umb "auth-service")))
    (manifest! (io/file umb "auth-service") {:project-id "auth-service" :parent "bookstore"})
    (leaf-module! (str (io/file umb "till-web")))
    (.mkdirs (io/file k8s ".git"))
    (spit (io/file k8s ".gitmodules")
          "[submodule \"keycloak-terraform\"]\n\tpath = terraform/keycloak-terraform\n\turl = ../keycloak-terraform.git\n")
    (manifest! k8s {:project-id "k8s-lab" :parent "bookstore"})
    (linked-worktree! (str (io/file k8s "terraform" "keycloak-terraform")))
    (str home)))

(defn- with-home
  "Call `f` with the JVM's `user.home` set to `home`, restored afterwards: the
   predicate reads a leading `~` through that property."
  [home f]
  (let [old (System/getProperty "user.home")]
    (System/setProperty "user.home" home)
    (try (f) (finally (System/setProperty "user.home" old)))))

(defn- fires-examples [rules]
  (into [] (mapcat (comp :fires :rule/examples)) rules))

(deftest the-examples-depend-on-the-tree-they-name
  (testing "under a home with no umbrella every :fires example stops firing and
            nothing else fails, so the green audit below judges the fixture tree"
    (let [rules    (published-rules)
          empty    (doto (io/file *root* "empty-home") .mkdirs)
          report   (with-home (str empty) #(gx/audit rules))
          failures (into [] (mapcat :failures) (:results report))]
      (is (= (set (map :rule/id rules)) (set (:failed report))))
      (is (= #{:check/fires} (set (map :check failures))))
      (is (= (set (fires-examples rules)) (set (map :example failures))))))
  (testing "the home is restored after the audit"
    (let [before (System/getProperty "user.home")]
      (with-home (str (io/file *root* "elsewhere")) (constantly nil))
      (is (= before (System/getProperty "user.home"))))))

(deftest the-rule-block-parses-and-holds-its-own-examples
  (let [rules  (published-rules)
        report (with-home (bookstore-home! *root*) #(gx/audit rules))]
    (is (= 4 (count rules)))
    (is (= [] (:failed report))
        (pr-str (remove #(= :ok (:status %)) (:results report))))
    (is (every? #(= :deny (:rule/verdict %)) rules))
    (is (every? #(= :pred/worktree-on-multi-project-root (get-in % [:rule/match :match/pred]))
                rules))))

(deftest every-rule-names-the-module-as-the-place-to-create-it
  (doseq [r (published-rules)]
    (is (re-find #"module" (:rule/reason r)) (:rule/id r))))

(deftest every-rule-names-what-makes-a-root
  (doseq [r (published-rules)]
    (is (str/includes? (:rule/reason r) ":type :workspace") (:rule/id r))
    (is (str/includes? (:rule/reason r) ".hive-project.edn") (:rule/id r))))

(deftest the-remedy-a-refusal-names-is-not-refused
  (testing "the umbrella itself is refused"
    (is (fires? (bash *umb* "git worktree add ../x"))))
  (testing "the module form the Bash and EnterWorktree reasons name passes, even
            for a module that has a submodule of its own"
    (is (not (fires? (bash *umb* (str "git -C " *umb* "/leaf worktree add "
                                      *umb* "/leaf-wt-topic -b feat/x origin/staging")))))
    (is (not (fires? (enter-worktree (str *umb* "/leaf-wt-topic")
                                     {:path (str *umb* "/leaf-wt-topic")})))))
  (testing "the ship form its reason names passes: repo the module, directory the umbrella"
    (is (not (fires? (ship *umb* "ship worktree add topic" {:repo "leaf" :directory *umb*}))))
    (is (not (fires? (ship *root* "ship worktree add topic" {:directory (str *umb* "/leaf")}))))))
