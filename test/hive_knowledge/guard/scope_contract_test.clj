;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-knowledge.guard.scope-contract-test
  "Pins the inputs the scope guards read that mutation round 2 (card
   20261120193733-5efa8273) showed untested: every key a path, project id or
   command can arrive under, every git option that takes a value, the scope
   sentinels, and the filesystem boundary (manifest keys, scan skips, cache)."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.agent-scope :as as]
            [hive-knowledge.guard.pred.project-scope :as ps]))

(defn- tmp-dir []
  (.toFile (java.nio.file.Files/createTempDirectory "guard-scope3" (make-array java.nio.file.attribute.FileAttribute 0))))

(defn- main-checkout []
  (let [d (tmp-dir)] (.mkdirs (io/file d ".git")) (str d)))

(defn- manifest! [dir m]
  (.mkdirs (io/file dir))
  (spit (io/file dir ps/manifest-name) (pr-str m)))

;; ---------------------------------------------------------------- project-scope: input keys

(deftest every-path-key-is-read
  (doseq [k [:file_path :path :directory :cwd :working_directory :file :notebook_path
             :dir :root :worktree :file-path :project-root]]
    (is (= ["/x"] (ps/input-strings {k "/x"} ps/path-keys)) (str k))))

(deftest every-project-id-key-is-read
  (doseq [k [:project_id :project-id :new_project_id :new-project-id]]
    (is (= ["p"] (ps/input-strings {k "p"} ps/project-id-keys)) (str k))))

(deftest scope-sentinels-name-no-project
  (doseq [s ["global" "auto" "nil"]]
    (is (nil? (ps/scope-target s)) s))
  (is (= "hive" (ps/scope-target "hive"))))

(deftest project-scope-reads-every-command-key
  (doseq [k [:command "command" :cmd "cmd"]]
    (is (= "ls /o" (#'ps/command-of {k "ls /o"})) (str k))))

;; ---------------------------------------------------------------- project-scope: violations

(def ^:private manifests
  {"/r"  {:project-id "r" :parent "p"}
   "/o"  {:project-id "o"}
   "/q"  {:project-id "p"}})

(def ^:private fx {:manifest-at manifests :descendant-ids (constantly #{}) :home "/h"})

(defn- violations [input]
  (ps/violations {:cwd "/r" :tool/input input} {} fx))

(deftest the-root-and-its-parent-are-allowed
  (is (= [] (violations {:project_id "r"})) "the session's own project")
  (is (= [] (violations {:project_id "p"})) "its declared parent")
  (is (= [{:kind :project :value "o"}] (violations {:project_id "o"}))))

(deftest paths-are-judged-against-the-root
  (is (= [{:kind :path :value "/o/x"}] (violations {:file_path "/o/x"}))
      "a path under another project's manifest is outside")
  (is (= [] (violations {:file_path "/r/src/x"})) "a path under the root is inside")
  (is (= [] (violations {:file_path "/q/x"})) "a path under the allowed parent is inside")
  (is (= [{:kind :path :value "/o/y"}] (violations {:command "cat /o/y"}))
      "and so is a path a shell command names"))

;; ---------------------------------------------------------------- project-scope: filesystem

(deftest read-manifest-keeps-only-id-and-parent
  (let [d (tmp-dir)]
    (manifest! d {:project-id "a" :parent "b" :extra 1})
    (is (= {:project-id "a" :parent "b"} (ps/read-manifest (str d))))))

(deftest scan-skips-build-and-dependency-dirs
  (let [root (tmp-dir)]
    (manifest! root {:project-id "root"})
    (manifest! (io/file root "child") {:project-id "child"})
    (doseq [skip ["node_modules" "target" "out" "build"]]
      (manifest! (io/file root skip) {:project-id skip}))
    (is (= #{"root" "child"} (ps/scan-ids (str root) 2)))))

(deftest descendant-ids-are-cached
  (let [root (tmp-dir)]
    (manifest! (io/file root "a") {:project-id "a"})
    (is (= #{"a"} (ps/cached-descendant-ids (str root))))
    (manifest! (io/file root "b") {:project-id "b"})
    (is (= #{"a"} (ps/cached-descendant-ids (str root)))
        "a second call within the TTL answers the cached scan")))

(deftest filesystem-fx-wires-the-real-lookups
  (let [f (ps/filesystem-fx)]
    (is (= #{:manifest-at :descendant-ids :checkout-of :home} (set (keys f))))
    (is (= (System/getProperty "user.home") (:home f)))
    (is (= ps/read-manifest (:manifest-at f)))
    (is (= ps/cached-descendant-ids (:descendant-ids f)))
    (is (= ps/main-checkout (:checkout-of f)))))

;; ---------------------------------------------------------------- agent-scope

(deftest git-options-that-take-a-value-do-not-hide-the-subcommand
  (let [main (main-checkout)]
    (doseq [[opt v] [["-c" "core.x=y"] ["--git-dir" "/g/.git"] ["--work-tree" "/g"]
                     ["--namespace" "ns"] ["--exec-path" "/usr/lib/git-core"]]]
      (is (= [main] (as/switch-dirs (str "git " opt " " v " switch feature") main)) opt)
      (is (true? (as/pred-git-switch-in-main-checkout
                  {:tool/input {:command (str "git " opt " " v " checkout x")} :cwd main} {}))
          (str opt " cannot be used to slip a switch past the guard")))))

(deftest agent-scope-reads-every-command-key
  (let [main (main-checkout)]
    (doseq [k [:command "command" :cmd "cmd"]]
      (is (true? (as/pred-git-switch-in-main-checkout {:tool/input {k "git switch x"} :cwd main} {}))
          (str k)))))

(deftest main-checkout-on-a-non-path-is-false
  (is (false? (as/main-checkout? 42)))
  (is (false? (as/main-checkout? nil))))

(deftest an-inner-predicate-that-throws-holds-nothing
  (gm/register-pred! :pred/scope-contract-test-throws (fn [_ _] (throw (ex-info "boom" {}))))
  (is (false? (as/pred-by-agent {:tool/input {:command "x"} :cwd "/" :agent/id "ling-7"}
                                {:match/and-pred :pred/scope-contract-test-throws
                                 :match/agent-allow-re "coordinator.*"}))))