;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.umbrella-worktree
  "`:pred/worktree-on-multi-project-root`: a worktree created ON a multi-project
   root instead of in one of its modules.

   ~/PP/bookstore is an umbrella git repository: its `.gitmodules` lists 57
   submodules and its `.hive-project.edn` says `:type :workspace`. A worktree
   of the umbrella itself drags a whole copy of the platform along and hides
   where the real work is; worktrees belong in the module repos
   (`git -C <root>/<module> worktree add ...`).

   A directory is a multi-project root when its nearest `.git` (directory OR
   file) is the top level of a repository whose `.gitmodules` holds at least
   one `[submodule ` section AND either its own `.hive-project.edn` declares
   `:type :workspace`, or at least `min-project-submodules` of its checked-out
   submodules carry their own `.hive-project.edn` (see `root-signal`). A linked
   worktree of an umbrella carries the same manifest, so it is a root as well.
   A module repository that merely has submodules of its own (a leaf library,
   vendored terraform modules) is NOT a root.

   The predicate matches on any of three surfaces:

     shell           some `git worktree add` of the command runs in a root,
                     following `cd` and every `git -C dir`
     EnterWorktree   the call CREATES a worktree (no `path`, or a `name`) while
                     the event's `:cwd` is a root; entering an existing worktree
                     by `path` is allowed
     mcp__hive__git  `ship worktree enter` / `ship worktree add` whose
                     `directory` (resolved against the event cwd, else the cwd)
                     is a root, unless a `repo` input names a sub-path whose
                     top level is not a root

   Total: no `:cwd`, an unreadable path, an unparseable command and an
   unreadable `.gitmodules` or manifest each match nothing rather than
   throwing."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.pred.project-scope :as ps]
            [malli.core :as m]))

(def Event
  "A GuardEvent, judged on data the harness stamped onto it."
  (m/schema [:map {:closed false}]))

(def MatchSpec
  "The `:match/*` map of a GuardRule."
  (m/schema [:map {:closed false}]))

;;; --- the multi-project root ------------------------------------------------

(def submodule-section
  "The line prefix a `.gitmodules` file carries, one per submodule."
  "[submodule ")

(defn- top-level
  "The nearest directory at or above `dir` holding a `.git` (a directory OR a
   file, so a linked worktree answers too), or nil."
  [dir]
  (try
    (loop [f (some-> dir io/file .getAbsoluteFile)]
      (when f
        (if (.exists (io/file f ".git"))
          (.getPath f)
          (recur (.getParentFile f)))))
    (catch Exception _unreadable-path nil)))

(m/=> top-level [:=> [:cat :any] [:maybe :string]])

(def workspace-type
  "The `:type` an HCR umbrella's `.hive-project.edn` declares."
  :workspace)

(def min-project-submodules
  "How many checked-out submodules carrying their own `.hive-project.edn` make
   a repository a multi-project root without a workspace manifest."
  2)

(defn- manifest
  "The map in `dir`'s `.hive-project.edn`, or nil when absent, unreadable or
   not a map."
  [dir]
  (try
    (let [f (io/file dir ps/manifest-name)]
      (when (.isFile f)
        (let [v (edn/read-string (slurp f))]
          (when (map? v) v))))
    (catch Exception _unreadable-manifest nil)))

(defn- project-dir?
  "True when `dir` carries a `.hive-project.edn` naming a `:project-id`."
  [dir]
  (string? (:project-id (manifest dir))))

(defn gitmodules-paths
  "The submodule paths a `.gitmodules` text declares (its `path = p` lines),
   in order. Pure."
  [text]
  (into []
        (keep (fn [line]
                (let [l (str/trim line)
                      i (str/index-of l "=")]
                  (when (and i (= "path" (str/trim (subs l 0 i))))
                    (not-empty (str/trim (subs l (inc i))))))))
        (str/split-lines (or text ""))))

(m/=> gitmodules-paths [:=> [:cat [:maybe :string]] [:vector :string]])

(defn root-signal
  "Why the repository at or above `dir` is a multi-project root, or nil when it
   is not. Both readings need a `.gitmodules` with at least one `[submodule `
   section at the repository top level:

     {:top t :signal :workspace-manifest}  its own `.hive-project.edn` declares
                                           `:type :workspace` (the HCR umbrella;
                                           a linked worktree of it carries the
                                           same manifest)
     {:top t :signal :project-submodules   at least `min-project-submodules`
      :submodules [p ...]}                 checked-out submodules carry their
                                           own `.hive-project.edn`

   A repository that merely has submodules (a module with a leaf library, a
   repo vendoring terraform modules) is not a root. nil or unreadable: nil."
  [dir]
  (try
    (when-let [top (top-level dir)]
      (let [g    (io/file top ".gitmodules")
            text (when (.isFile g) (slurp g))]
        (when (and text
                   (some #(str/starts-with? (str/trim %) submodule-section)
                         (str/split-lines text)))
          (if (= workspace-type (:type (manifest top)))
            {:top top :signal :workspace-manifest}
            (let [projects (filterv #(project-dir? (io/file top %))
                                    (gitmodules-paths text))]
              (when (<= min-project-submodules (count projects))
                {:top top :signal :project-submodules :submodules projects}))))))
    (catch Exception _unreadable-modules nil)))

(m/=> root-signal [:=> [:cat :any]
                   [:maybe [:map [:top :string] [:signal :keyword]]]])

(defn multi-project-root?
  "True when `root-signal` names a reason the repository at or above `dir` is
   a multi-project root. nil or unreadable: false."
  [dir]
  (some? (root-signal dir)))

(m/=> multi-project-root? [:=> [:cat :any] :boolean])

;;; --- the shell reading -----------------------------------------------------

(def ^:private git-options-with-value
  #{"-c" "--git-dir" "--work-tree" "--namespace" "--exec-path"})

(defn- git-invocation
  "For a token vector headed by git: {:subcommand s :args tail :dirs [d ...]}.
   Global options before the subcommand are skipped; every `-C dir` is kept in
   `:dirs`, in order (git applies each relative to the one before)."
  [toks]
  (loop [[t & more] (rest toks) dirs []]
    (cond
      (nil? t)                   {:subcommand nil :args [] :dirs dirs}
      (= "-C" t)                 (recur (rest more) (conj dirs (first more)))
      (git-options-with-value t) (recur (rest more) dirs)
      (str/starts-with? t "-")   (recur more dirs)
      :else                      {:subcommand t :args (vec more) :dirs dirs})))

(defn- expand-home
  "`d` with a leading `~` replaced by the user's home. A shell would; the
   tokenizer hands `~` through literally, so without this an absolute spelling
   through the home directory would resolve as if it were relative."
  [d]
  (let [home (System/getProperty "user.home")]
    (cond
      (= "~" d)            home
      (str/starts-with? d "~/") (str home (subs d 1))
      :else                d)))

(defn- resolve-dir
  "`d` (home-expanded) resolved against `base`. Blank `d` is `base`; a relative
   `d` with no base is nil."
  [base d]
  (let [d (some-> d expand-home)]
    (cond
      (str/blank? d)             base
      (.isAbsolute (io/file d))  d
      (str/blank? base)          nil
      :else                      (str (io/file base d)))))

(defn- head-basename [toks]
  (let [h (or (first toks) "")]
    (if (str/includes? h "/") (last (str/split h #"/")) h)))

(defn- first-operand
  "The first token of `toks` that is not a flag, or nil."
  [toks]
  (some (fn [a] (when-not (str/starts-with? a "-") a)) toks))

(defn- worktree-add?
  "True when the git invocation `toks` runs `worktree add`: the subcommand is
   `worktree` and the first token after it, skipping flags, is `add`."
  [toks]
  (let [{:keys [subcommand args]} (git-invocation toks)]
    (and (= "worktree" subcommand)
         (= "add" (first-operand args)))))

(defn worktree-add-dirs
  "The directories in which `command` runs `git worktree add`, starting from
   `cwd`, following `cd` segments in order and then each `git -C dir` of the
   invocation, as git composes them. A directory that cannot be resolved is
   nil. Pure."
  [command cwd]
  (:hits
   (reduce (fn [{:keys [dir] :as acc} toks]
             (case (head-basename toks)
               "cd"  (assoc acc :dir (resolve-dir dir (second toks)))
               "git" (if (worktree-add? toks)
                       (update acc :hits conj
                               (reduce resolve-dir dir (:dirs (git-invocation toks))))
                       acc)
               acc))
           {:dir cwd :hits []}
           (gm/tokenize (or command "")))))

(m/=> worktree-add-dirs [:=> [:cat :any :any] [:vector [:maybe :string]]])

;;; --- the tool readings -----------------------------------------------------

(defn- command-of [event]
  (let [in (:tool/input event)]
    (some #(let [v (get in %)] (when (string? v) v))
          [:command "command" :cmd "cmd"])))

(defn- input-string
  "The non-blank string `event`'s tool input carries under `k` or its name."
  [event k]
  (let [in (:tool/input event)
        v  (when (map? in) (or (get in k) (get in (name k))))]
    (when (and (string? v) (not (str/blank? v))) v)))

(defn- event-dir
  "The event's cwd, a leading `~` read as the home directory (a rule's
   examples may spell it so), or nil."
  [event]
  (some-> (gm/event-cwd event) expand-home))

(defn- creates-worktree?
  "True when an `EnterWorktree` call CREATES a worktree: no `path` input, or a
   `name` given. Entering an existing worktree by `path` is not a creation."
  [event]
  (or (nil? (input-string event :path))
      (some? (input-string event :name))))

(defn- ship-worktree?
  "True when the tool is `mcp__hive__git` AND its command matches
   `ship worktree (enter|add)`."
  [event]
  (let [tool (gm/normalize-tool-name (:tool/name event))
        cmd  (some-> (command-of event) str/trim)]
    (and (= "git" tool)
         (string? cmd)
         (boolean (re-matches #"(?s)ship\s+worktree\s+(?:enter|add)\b.*" cmd)))))

(defn- ship-target-root?
  "True when a `ship worktree enter|add` resolves to a multi-project root: its
   `directory` input resolved against the event's cwd (the cwd itself when
   absent), against which a `repo` sub-path is resolved in turn. A `repo`
   naming a module (whose top level is not a root) allows."
  [event]
  (let [dir (resolve-dir (event-dir event) (input-string event :directory))]
    (if-let [repo (input-string event :repo)]
      (multi-project-root? (resolve-dir dir repo))
      (multi-project-root? dir))))

(defn pred-worktree-on-multi-project-root
  "`:pred/worktree-on-multi-project-root`: see the namespace docstring."
  [event _match-spec]
  (let [cwd  (event-dir event)
        tool (gm/normalize-tool-name (:tool/name event))]
    (boolean
     (and (gm/tool-event? event)
          (or (some multi-project-root? (worktree-add-dirs (command-of event) cwd))
              (and (= "enterworktree" tool)
                   (creates-worktree? event)
                   (multi-project-root? cwd))
              (and (ship-worktree? event)
                   (ship-target-root? event)))))))

(m/=> pred-worktree-on-multi-project-root [:=> [:cat Event MatchSpec] :boolean])

;;; --- registration -----------------------------------------------------------

(defn register-preds!
  "Install this namespace's predicate in the guard registry. Idempotent."
  []
  (gm/register-pred! :pred/worktree-on-multi-project-root
                     #'pred-worktree-on-multi-project-root))

(m/=> register-preds! [:=> [:cat] :keyword])

(register-preds!)
