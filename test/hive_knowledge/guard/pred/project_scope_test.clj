;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.project-scope-test
  "Session project scope. The pure judgement runs over a stub filesystem (a
   map of manifests); the boundary runs against a THROWAWAY directory tree
   created and deleted per test."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.pred.project-scope :as ps])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

;;; --- stub filesystem -----------------------------------------------------------

(def ^:private manifests
  {"/w/ws"            {:project-id "ws"}
   "/w/ws/a"          {:project-id "a" :parent "ws"}
   "/w/ws/a/deep"     {:project-id "a-deep" :parent "a"}
   "/w/wt/a-fix"      {:project-id "a" :parent "ws"}
   "/w/other"         {:project-id "other"}
   "/w/other/b"       {:project-id "b" :parent "other"}})

(def ^:private stub-fx
  {:manifest-at    manifests
   :descendant-ids (fn [root] (if (= "/w/ws" root) #{"ws" "a" "a-deep"} #{}))
   :home           "/h/u"})

(defn- ev
  ([tool input] (ev "/w/ws/a" tool input))
  ([cwd tool input]
   {:guard/phase :pre-tool :guard/harness :claude-code :cwd cwd
    :tool/name tool :tool/input input}))

(defn- judge
  ([event] (judge event {}))
  ([event spec] (ps/violations event spec stub-fx)))

;;; --- reading the call -------------------------------------------------------------

(deftest input-strings-reach-every-depth
  (is (= ["/x" "/y" "/z"]
         (ps/input-strings {:directory "/x"
                            :operations [{:tool "memory" :directory "/y"}
                                         {"cwd" "/z" :n 1}]}
                           ps/path-keys)))
  (is (= ["a" "b"] (ps/input-strings {:scopes ["a" "b" 3]} ps/scope-keys)))
  (is (= [] (ps/input-strings {:directory "  " :other "/x"} ps/path-keys))))

(deftest shell-paths-follow-cd-and-dash-C
  (is (= ["/w/other/x"] (ps/shell-paths "cat /w/other/x" "/w/ws" "/h/u")))
  (is (= ["/h/u/PP/b"] (ps/shell-paths "ls ~/PP/b" "/w/ws" "/h/u")))
  (is (= ["/w/other" "/w/other/b/f"] (ps/shell-paths "cd ../other && cat ./b/f" "/w/ws" "/h/u")))
  (is (= ["/w/other"] (ps/shell-paths "git -C /w/other log" "/w/ws" "/h/u")))
  (testing "words that only mention a path are not paths"
    (is (= [] (ps/shell-paths "git commit -m 'see /w/other'" "/w/ws" "/h/u")))
    (is (= [] (ps/shell-paths "echo hello" "/w/ws" "/h/u")))))

(deftest a-listed-main-classpath-is-not-a-project-path
  (let [hive-agent "/h/u/PP/hive/hive-agent"
        reaches?   (fn [cmd] (boolean (some #(ps/under? % hive-agent)
                                             (ps/shell-paths cmd "/w/ws" "/h/u"))))]
    (testing "friction 0d3086e1: the ss-monitor -cp operand is a classpath"
      (let [cmd "bb -cp ~/PP/hive/hive-agent/bb -m hive-agent.ss-monitor --path /h/u/.local/share/hive-agent/sixth-sense.edn"]
        (is (contains? ps/classpath-mains "hive-agent.ss-monitor"))
        (is (not (reaches? cmd)))
        (is (= ["/h/u/.local/share/hive-agent/sixth-sense.edn"] (ps/shell-paths cmd "/w/ws" "/h/u"))
            "the other operands are still collected")
        (is (not (reaches? "bb -classpath ~/PP/hive/hive-agent/bb -m hive-agent.ss-monitor"))
            "-classpath means the same as -cp")))
    (testing "the narrowing is pinned to the listed main, not to -cp"
      (is (reaches? "bb -cp ~/PP/hive/hive-agent/bb -m some.other.main --path /h/u/x.edn"))
      (is (reaches? "bb -cp ~/PP/hive/hive-agent/bb script.clj"))
      (is (reaches? "bb -cp ~/PP/hive/hive-agent/bb -m some.other.main && bb -m hive-agent.ss-monitor")
          "a listed main in another segment does not exempt this one"))
    (testing "only the -cp operand is skipped"
      (is (reaches? "bb -cp /tmp/cp -m hive-agent.ss-monitor --path ~/PP/hive/hive-agent/x.edn"))
      (is (reaches? "cd ~/PP/hive/hive-agent && bb -cp ./bb -m hive-agent.ss-monitor")
          "cd is still followed"))))

(deftest the-main-that-runs-decides-the-classpath-skip
  (let [hive-agent "/h/u/PP/hive/hive-agent"
        reaches?   (fn [cmd] (boolean (some #(ps/under? % hive-agent)
                                             (ps/shell-paths cmd "/w/ws" "/h/u"))))]
    (testing "--classpath is a classpath flag too"
      (is (= #{2} (ps/classpath-operand-indices ["bb" "--classpath" "cp" "-m" "hive-agent.ss-monitor"])))
      (is (not (reaches? "bb --classpath ~/PP/hive/hive-agent/bb -m hive-agent.ss-monitor"))))
    (testing "a -m in value position is an operand, not the -m flag"
      (is (= #{} (ps/classpath-operand-indices
                  ["bb" "-cp" "cp" "-e" "-m" "hive-agent.ss-monitor"])))
      (is (reaches? "bb -cp ~/PP/hive/hive-agent/bb -e -m hive-agent.ss-monitor")))
    (testing "the last -m is the main that runs"
      (is (= #{} (ps/classpath-operand-indices
                  ["bb" "-cp" "cp" "-m" "hive-agent.ss-monitor" "-m" "other.main"])))
      (is (reaches? "bb -cp ~/PP/hive/hive-agent/bb -m hive-agent.ss-monitor -m other.main"))
      (is (= #{2} (ps/classpath-operand-indices
                   ["bb" "-cp" "cp" "-m" "other.main" "-m" "hive-agent.ss-monitor"]))))
    (testing "shell-paths* is unfiltered: it keeps the listed main's classpath"
      (is (= ["/h/u/PP/hive/hive-agent/bb" "/h/u/x.edn"]
             (ps/shell-paths* "bb -cp ~/PP/hive/hive-agent/bb -m hive-agent.ss-monitor --path ~/x.edn"
                              "/w/ws" "/h/u")))
      (is (= ["/h/u/x.edn"]
             (ps/shell-paths "bb -cp ~/PP/hive/hive-agent/bb -m hive-agent.ss-monitor --path ~/x.edn"
                             "/w/ws" "/h/u"))))))

(deftest scope-values
  (is (= :all (ps/scope-target "all")))
  (is (= :all (ps/scope-target " ALL ")))
  (is (= "x" (ps/scope-target "scope:project:x")))
  (is (= "hive-carto" (ps/scope-target "hive-carto")))
  (is (nil? (ps/scope-target "global")))
  (is (nil? (ps/scope-target "topic:programming:design")))
  (is (nil? (ps/scope-target "/abs/path"))))

(deftest a-carto-worktree-scope-id-names-the-project-before-the-at
  (is (= "hive-assay" (ps/scope-target "hive-assay@feat~advert-lab")))
  (is (= "baston" (ps/scope-target "baston@main")))
  (is (= "hive-assay" (ps/scope-target "scope:project:hive-assay@feat~advert-lab")))
  (is (nil? (ps/scope-target "@main")))
  (let [fx   {:manifest-at    {"/p/hive"            {:project-id "hive"}
                               "/p/hive/hive-assay" {:project-id "hive-assay" :parent "hive"}
                               "/p/baston"          {:project-id "baston"}}
              :descendant-ids (fn [root] (if (= "/p/hive" root) #{"hive" "hive-assay"} #{}))
              :home           "/h/u"}
        call (fn [scope]
               (ps/violations (ev "/p/hive" "mcp__hive__code"
                                  {:command "carto write-form" :scope scope})
                              {} fx))]
    (testing "a session rooted at hive may write to its child's worktree scope"
      (is (= [] (call "hive-assay@feat~advert-lab"))))
    (testing "another workspace's worktree scope still fires"
      (is (= [{:kind :project :value "baston"}] (call "baston@main"))))))

;;; --- judging the call ----------------------------------------------------------

(deftest the-root-is-the-topmost-manifest
  (is (= ["/w/ws" {:project-id "ws"}] (ps/session-root "/w/ws/a/deep/src" manifests)))
  (is (nil? (ps/session-root "/tmp/x" manifests))))

(deftest root-and-children-are-allowed
  (is (= [] (judge (ev "Read" {:file_path "/w/ws/a/src/core.clj"}))))
  (is (= [] (judge (ev "Read" {:file_path "/w/ws/README.md"}))))
  (is (= [] (judge (ev "mcp__hive__project" {:command "kanban list" :directory "/w/ws"}))))
  (is (= [] (judge (ev "mcp__hive__memory" {:command "query" :project_id "a-deep"}))))
  (testing "a worktree of a child, outside the root directory, is the child"
    (is (= [] (judge (ev "Bash" {:command "git -C /w/wt/a-fix status"})))))
  (testing "a path that belongs to no project is not judged"
    (is (= [] (judge (ev "Bash" {:command "ls /tmp /h/u/.claude"})))))
  (testing "global and auto scopes stay free"
    (is (= [] (judge (ev "mcp__hive__memory" {:command "search" :scope "global"}))))))

(deftest another-project-is-a-violation
  (is (= [{:kind :path :value "/w/other/b/x.clj"}]
         (judge (ev "Read" {:file_path "/w/other/b/x.clj"}))))
  (is (= [{:kind :path :value "/w/other"}]
         (judge (ev "Bash" {:command "cd /w/other && ls"}))))
  (is (= [{:kind :project :value "other"}]
         (judge (ev "mcp__hive__memory" {:command "query" :project_id "other"}))))
  (is (= [{:kind :project :value "b"}]
         (judge (ev "mcp__hive__code" {:command "carto search" :scope "b"}))))
  (is (= [{:kind :path :value "/w/other/b"}]
         (judge (ev "mcp__hive__swarm" {:command "agent spawn" :cwd "/w/other/b"}))))
  (testing "nested inside a batch"
    (is (= [{:kind :path :value "/w/other"}]
           (judge (ev "mcp__hive__multi" {:operations [{:tool "kanban" :directory "/w/other"}]}))))))

(deftest scope-all-is-a-violation-unless-allowed
  (is (= [{:kind :all :value "all"}]
         (judge (ev "mcp__hive__project" {:command "kanban list" :scope "all"}))))
  (is (= [] (judge (ev "mcp__hive__project" {:command "kanban list" :scope "all"})
                   {:match/allow-all-scope true}))))

;;; --- friction 0de07d06: `swarm broadcast`'s scope is a route, not a project ---

(defn- broadcast [tool command scope & {:as more}]
  (judge (ev tool (merge {:command command :scope scope :prompt "brief"} more))))

(deftest broadcast-route-values-are-not-project-ids
  (doseq [tool    ["mcp__hive__swarm" "swarm"]
          command ["agent broadcast" "broadcast" "  agent   broadcast "]
          scope   ["children" "session"]]
    (testing (str tool " " (pr-str command) " scope=" scope)
      (is (= [] (broadcast tool command scope)))))
  (testing "scope=project routes by project_id; project_id is what is judged"
    (is (= [] (broadcast "mcp__hive__swarm" "agent broadcast" "project" :project_id "a")))
    (is (= [{:kind :project :value "other"}]
           (broadcast "mcp__hive__swarm" "agent broadcast" "project" :project_id "other")))
    (is (= [{:kind :project :value "other"}]
           (broadcast "swarm" "broadcast" "project" :project_id "other"))))
  (testing "the agent tool's own broadcast command"
    (is (= [] (broadcast "agent" "broadcast" "children"))))
  (testing "scope=all reaches every live ling of every project: still judged as :all"
    (is (= [{:kind :all :value "all"}] (broadcast "mcp__hive__swarm" "agent broadcast" "all")))
    (is (= [] (judge (ev "mcp__hive__swarm" {:command "agent broadcast" :scope "all" :prompt "p"})
                     {:match/allow-all-scope true})))))

(deftest a-route-word-outside-a-broadcast-is-still-a-project-id
  (testing "another tool"
    (is (= [{:kind :project :value "children"}]
           (judge (ev "mcp__hive__memory" {:command "search" :scope "children"}))))
    (is (= [{:kind :project :value "session"}]
           (judge (ev "mcp__hive__code" {:command "carto search" :scope "session"})))))
  (testing "another swarm command"
    (is (= [{:kind :project :value "children"}]
           (judge (ev "mcp__hive__swarm" {:command "agent dispatch" :scope "children"}))))
    (is (= [{:kind :project :value "children"}]
           (judge (ev "mcp__hive__swarm" {:command "agent broadcastx" :scope "children"}))))
    (is (= [{:kind :project :value "children"}]
           (judge (ev "mcp__hive__swarm" {:command "dag broadcast" :scope "children"})))))
  (testing "a broadcast-looking command on a tool that has no broadcast"
    (is (= [{:kind :project :value "children"}]
           (judge (ev "mcp__hive__memory" {:command "broadcast" :scope "children"})))))
  (testing "only the broadcast call's own scope is a route, not a scope nested in it"
    (is (= [{:kind :project :value "children"}]
           (judge (ev "mcp__hive__swarm" {:command "agent broadcast" :scope "session"
                                          :meta {:scope "children"}})))))
  (testing "a real project in the broadcast scope is still judged"
    (is (= [{:kind :project :value "other"}]
           (broadcast "mcp__hive__swarm" "agent broadcast" "other")))))

(deftest broadcast-through-the-multi-tool
  (testing "single dispatch {tool command}"
    (is (= [] (judge (ev "mcp__hive__multi" {:tool "agent" :command "broadcast" :scope "children"
                                             :prompt "p"}))))
    (is (= [] (judge (ev "multi" {"tool" "Agent" "command" "broadcast" "scope" "session"}))))
    (is (= [{:kind :project :value "children"}]
           (judge (ev "mcp__hive__multi" {:tool "memory" :command "search" :scope "children"})))))
  (testing "a batch judges each operation on its own"
    (is (= [{:kind :project :value "children"}]
           (judge (ev "mcp__hive__multi"
                      {:operations [{:tool "agent" :command "broadcast" :scope "session" :prompt "p"}
                                    {:tool "memory" :command "search" :scope "children"}]})))))
  (testing "operations inherit a top-level tool and command, as batch-route does"
    (is (= [] (judge (ev "mcp__hive__multi"
                         {:tool "agent" :command "broadcast"
                          :operations [{:scope "children" :prompt "p"}]})))))
  (testing "scope=all and a foreign project_id through multi are still judged"
    (is (= [{:kind :all :value "all"}]
           (judge (ev "mcp__hive__multi" {:tool "agent" :command "broadcast" :scope "all"}))))
    (is (= [{:kind :project :value "other"}]
           (judge (ev "mcp__hive__multi" {:tool "agent" :command "broadcast" :scope "project"
                                          :project_id "other"})))))
  (testing "a DSL call is not single dispatch: its scope stays judged"
    (is (= [{:kind :project :value "children"}]
           (judge (ev "mcp__hive__multi" {:tool "agent" :command "broadcast" :scope "children"
                                          :dsl [["h!" {:message "x"}]]}))))))

(deftest allow-projects-widens-the-session
  (is (= [] (judge (ev "Read" {:file_path "/w/other/b/x.clj"})
                   {:match/allow-projects ["b"]}))))

(deftest a-session-in-a-linked-worktree-roots-at-its-main-checkout
  (let [fx  (assoc stub-fx :checkout-of {"/w/wt/a-fix" "/w/ws/a"})
        in-wt (fn [input] (ps/violations (ev "/w/wt/a-fix" "Read" input) {} fx))]
    (is (= [] (in-wt {:file_path "/w/ws/a-deep/x.clj"})))
    (is (= [] (in-wt {:file_path "/w/ws/README.md"})))
    (is (= [{:kind :path :value "/w/other/x"}] (in-wt {:file_path "/w/other/x"})))))

(deftest a-new-child-whose-manifest-lives-only-in-a-worktree-is-inside
  ;; ~/PP/hive/hive-new has no manifest on its main checkout yet; the feature
  ;; branch in /w/wt/new-feat carries {:project-id "new"}. :checkout-of maps
  ;; a worktree to its main checkout and every other dir to itself, as the
  ;; real `main-checkout` does.
  (let [checkouts {"/w/wt/new-feat" "/w/ws/new"
                   "/w/wt/b-feat"   "/w/other/b"}
        fx   (-> stub-fx
                 (assoc-in [:manifest-at "/w/wt/new-feat"] {:project-id "new" :parent "ws"})
                 (assoc-in [:manifest-at "/w/wt/b-feat"] {:project-id "b2"})
                 (assoc :checkout-of (fn [d] (get checkouts d d))))
        call (fn [path] (ps/violations (ev "Read" {:file_path path}) {} fx))]
    (is (= [] (call "/w/wt/new-feat/src/x.clj")))
    (testing "the session still has a root, so the empty answer is a judgement"
      (is (= [{:kind :path :value "/w/other/b/x.clj"}] (call "/w/other/b/x.clj"))))
    (testing "a worktree of a repo outside the root still fires"
      (is (= [{:kind :path :value "/w/wt/b-feat/y.clj"}] (call "/w/wt/b-feat/y.clj"))))))

(deftest a-worktree-of-a-checkout-under-the-root-is-a-child
  (let [checkouts {"/w/wt/new-fix" "/w/ws/new"
                   "/w/wt/far-fix" "/w/far"}
        fx  {:manifest-at    {"/w/ws"          {:project-id "ws"}
                              "/w/wt/new-fix"  {:project-id "new" :parent "ws"}
                              "/w/wt/far-fix"  {:project-id "far"}}
             :descendant-ids (fn [root] (if (= "/w/ws" root) #{"ws"} #{}))
             :checkout-of    #(get checkouts % %)
             :home           "/h/u"}
        run (fn [cwd input] (ps/violations (ev cwd "Read" input) {} fx))]
    (testing "the main checkout has no manifest yet: the worktree's id is a child"
      (is (= #{"new"} (ps/worktree-child-ids ["/w/wt/new-fix/src"] "/w/ws"
                                             (:manifest-at fx) (:checkout-of fx))))
      (is (= [] (run "/w/wt/new-fix" {:file_path "/w/wt/new-fix/src/x.clj"})))
      (is (= [] (run "/w/wt/new-fix" {:project_id "new"})))
      (is (= [] (run "/w/ws" {:file_path "/w/wt/new-fix/deps.edn" :project_id "new"})))
      (is (= [] (run "/w/ws" {:file_path "/w/wt/new-fix/deps.edn"}))))
    (testing "the id alone, with no path into the worktree, is not admitted"
      (is (= [{:kind :project :value "new"}] (run "/w/ws" {:project_id "new"}))))
    (testing "a worktree whose main checkout is outside the root stays foreign"
      (is (= #{} (ps/worktree-child-ids ["/w/wt/far-fix"] "/w/ws"
                                        (:manifest-at fx) (:checkout-of fx))))
      (is (= [{:kind :path :value "/w/wt/far-fix/x.clj"}]
             (run "/w/ws" {:file_path "/w/wt/far-fix/x.clj"})))
      (is (= [{:kind :project :value "far"}]
             (run "/w/ws" {:file_path "/w/wt/new-fix/x" :project_id "far"}))))
    (testing "a main checkout itself is never promoted by this rule"
      (is (= #{} (ps/worktree-child-ids ["/w/ws/src"] "/w/ws"
                                        (:manifest-at fx) (:checkout-of fx)))))))

(deftest a-skipped-classpath-still-admits-its-worktree-child
  ;; The classpath operand of a listed main is not JUDGED, but it still names
  ;; a path the call reaches, so a worktree child it points into is admitted.
  (let [checkouts {"/w/wt/new-fix" "/w/ws/new"}
        fx  {:manifest-at    {"/w/ws"         {:project-id "ws"}
                              "/w/wt/new-fix" {:project-id "new" :parent "ws"}}
             :descendant-ids (fn [root] (if (= "/w/ws" root) #{"ws"} #{}))
             :checkout-of    #(get checkouts % %)
             :home           "/h/u"}
        run (fn [input] (ps/violations (ev "/w/ws" "Bash" input) {} fx))]
    (is (= [] (run {:command "bb -cp /w/wt/new-fix/bb -m hive-agent.ss-monitor"
                    :project_id "new"}))
        "the id is admitted through the unjudged classpath path")
    (is (= [{:kind :project :value "new"}]
           (run {:command "bb -m hive-agent.ss-monitor" :project_id "new"}))
        "without the path the id alone is still refused")))

(deftest a-session-outside-every-project-is-not-judged
  (is (= [] (judge (ev "/tmp/scratch" "Read" {:file_path "/w/other/b/x.clj"}))))
  (is (= [] (judge (ev nil "Read" {:file_path "/w/other/b/x.clj"})))))

;;; --- trifecta: soundness over generated calls --------------------------------------

(def ^:private dirs
  ["/w/ws" "/w/ws/a" "/w/ws/a/deep/src" "/w/wt/a-fix/src" "/w/other" "/w/other/b/src" "/tmp" "/h/u"])

(def ^:private ids ["ws" "a" "a-deep" "other" "b" "global" "all"])

(def ^:private gen-call
  (gen/let [cwd   (gen/elements (take 3 dirs))
            path  (gen/elements dirs)
            id    (gen/elements (remove #{"global" "all"} ids))
            scope (gen/elements ids)
            shape (gen/elements [:read :cd :project-id :scope])]
    {:cwd cwd
     :input (case shape
              :read       {:file_path (str path "/f.clj")}
              :cd         {:command (str "cd " path " && ls")}
              :project-id {:project_id id}
              :scope      {:scope scope})}))

(def ^:private outside-ids #{"other" "b"})

(defn- outside-path? [p]
  (str/starts-with? p "/w/other"))

(defn run-judge
  "Contract view: the call and the violations found for it."
  [{:keys [cwd input] :as call}]
  {:call call :found (judge (ev cwd "Tool" input))})

(defn- named
  "The paths and ids a generated call names."
  [input]
  (concat (keep input [:file_path :project_id :scope])
          (some-> (:command input) (subs 3) (str/split #" ") first vector)))

(defn- sound?
  "Every violation names a path or id outside ws, and a call that names an
   outside path or id, or \"all\", is reported."
  [{:keys [call found]}]
  (let [expect-outside (some #(or (outside-ids %) (= "all" %) (outside-path? %))
                             (named (:input call)))]
    (and (vector? found)
         (every? (fn [{:keys [kind value]}]
                   (case kind
                     :path    (outside-path? value)
                     :project (contains? outside-ids value)
                     :all     (= "all" value)))
                 found)
         (= (boolean expect-outside) (boolean (seq found))))))

(def ^:private cases
  {:inside   {:cwd "/w/ws/a" :input {:file_path "/w/ws/a/f.clj"}}
   :worktree {:cwd "/w/ws/a" :input {:command "cd /w/wt/a-fix/src && ls"}}
   :outside  {:cwd "/w/ws/a" :input {:file_path "/w/other/b/f.clj"}}
   :foreign  {:cwd "/w/ws"   :input {:project_id "other"}}
   :all      {:cwd "/w/ws"   :input {:scope "all"}}})

(defn- mutant-ignore-paths [{:keys [cwd input] :as call}]
  {:call call :found (ps/violations (ev cwd "Tool" (dissoc input :file_path :command)) {} stub-fx)})

(defn- mutant-allow-everything [call]
  {:call call :found []})

(defn- mutant-deny-everything [call]
  {:call call :found [{:kind :project :value "ws"}]})

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta session-scope-soundness
  hive-knowledge.guard.pred.project-scope-test/run-judge
  {:golden-path   "test/golden/guard/session-scope-soundness.edn"
   :cases         cases
   :gen           gen-call
   :pred          sound?
   :property-type :pred
   :num-tests     200
   :mutations     [["ignore-paths"      mutant-ignore-paths]
                   ["allow-everything"  mutant-allow-everything]
                   ["deny-everything"   mutant-deny-everything]]
   :assert        (fn [] (is (sound? (run-judge (:outside cases)))))})

;;; --- boundary: a real directory tree ---------------------------------------------

(def ^:dynamic *root* nil)

(defn- delete-tree! [f]
  (let [f (io/file f)]
    (when (.isDirectory f) (run! delete-tree! (.listFiles f)))
    (io/delete-file f true)))

(defn- manifest! [dir m]
  (.mkdirs (io/file dir))
  (spit (io/file dir ps/manifest-name) (pr-str m)))

(use-fixtures :each
  (fn [t]
    (let [root (str (Files/createTempDirectory "project-scope" (make-array FileAttribute 0)))]
      (try
        (manifest! (io/file root "ws") {:project-id "ws" :children [:discover]})
        (manifest! (io/file root "ws" "a") {:project-id "a" :parent "ws"})
        (manifest! (io/file root "wt" "a-fix") {:project-id "a" :parent "ws"})
        (manifest! (io/file root "other") {:project-id "other"})
        (.mkdirs (io/file root "ws" "a" "node_modules" "z"))
        (binding [*root* root] (t))
        (finally (delete-tree! root))))))

(defn- p [& parts] (str (apply io/file *root* parts)))

(def ^:private rule-spec
  {:match/pred :pred/outside-session-projects})

(deftest manifests-are-read-and-scanned
  (is (= {:project-id "ws"} (ps/read-manifest (p "ws"))))
  (is (nil? (ps/read-manifest (p "nowhere"))))
  (is (= #{"ws" "a"} (ps/scan-ids (p "ws") 2))))

(deftest a-linked-worktree-resolves-to-its-main-checkout
  (.mkdirs (io/file (p "ws" "a" ".git" "worktrees" "a-fix")))
  (spit (io/file (p "wt" "a-fix") ".git")
        (str "gitdir: " (p "ws" "a" ".git" "worktrees" "a-fix") "\n"))
  (is (= (p "ws" "a") (ps/main-checkout (p "wt" "a-fix"))))
  (is (= (p "ws" "a") (ps/main-checkout (p "ws" "a"))))
  (is (= (p "other") (ps/main-checkout (p "other"))))
  (testing "a ling in the worktree may reach a sibling of the main checkout"
    (is (not (ps/pred-outside-session-projects
              (ev (p "wt" "a-fix") "Read" {:file_path (p "ws" "README.md")})
              rule-spec)))
    (is (ps/pred-outside-session-projects
         (ev (p "wt" "a-fix") "Read" {:file_path (p "other" "x")})
         rule-spec))))

(deftest the-real-predicate-judges-the-real-tree
  (let [pred ps/pred-outside-session-projects
        e    (fn [cwd input] (ev cwd "Bash" input))]
    (is (pred (e (p "ws" "a") {:command (str "cat " (p "other" "x"))}) rule-spec))
    (is (not (pred (e (p "ws" "a") {:command (str "ls " (p "wt" "a-fix"))}) rule-spec)))
    (is (not (pred (e (p "ws" "a") {:command (str "ls " (p "ws"))}) rule-spec)))
    (is (not (pred (e (p "ws" "a") {:command "ls /"}) rule-spec)))
    (testing "an unreadable manifest is no project, not an error"
      (spit (io/file (p "other") ps/manifest-name) "{:project-id")
      (is (not (pred (e (p "ws" "a") {:command (str "cat " (p "other" "x"))}) rule-spec))))))

(deftest registering-is-a-registration-not-an-edit
  (ps/register-preds!)
  (is (contains? (set (gm/registered-preds)) :pred/outside-session-projects))
  (is (gm/matches? {:rule/match rule-spec}
                   (ev (p "ws") "Read" {:file_path (p "other" "f.clj")}))))
