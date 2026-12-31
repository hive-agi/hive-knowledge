;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.branch-lifecycle
  "Branch lifecycle: a session that opens a branch or worktree closes it.

   The rule: whatever a session branches, it merges into an integration branch
   (main, master or staging) and deletes, before it stops.

   One ledger, three moments:

     :pre-tool   a branch-creating call is about to run. A PENDING creation is
                 recorded: the repo's branches before the call, and the names
                 the call could give its branch (`creation-hints`).
     :pre-tool / :post-tool (any later call)
                 pending creations SETTLE: new branches whose name, or whose
                 worktree's basename, is a hint join the session's `:created`.
     :stop       every still-existing `:created` branch is judged unmerged,
                 in flight (no commits yet, live worktree) or merged but not
                 deleted.

   Only branches the session's own calls account for are attributed, so
   branches other sessions or lings create in the same repo meanwhile are
   never blamed on it.

   IMPURE EDGE, PURE RULE. Git reads happen in the enricher; the predicates
   read only the plain data it attaches. Pure decisions live in
   `hive-knowledge.guard.branch-attribution`.

   ESCAPE HATCH: `git config branch.<name>.hive-keep \"<reason>\"` exempts a
   branch that must outlive the session.

   Total: every git call is bounded by a timeout and every failure degrades to
   'nothing known'; a guard enricher must never break the seam."
  (:require [clojure.string :as str]
            [hive-guard.core.match :as gm]
            [malli.core :as m]
            [taoensso.timbre :as log]
            [hive-knowledge.guard.branch-attribution :as attr]
            [hive-knowledge.guard.ling-owned :as ling-owned])
  (:import (java.io File)
           (java.util.concurrent TimeUnit)))

(def integration-branches
  "Branches work is merged INTO. A branch reachable from any of them — local or
   on origin — is merged."
  ["main" "master" "staging"])

(def ^:private ^:const git-timeout-ms 3000)

(def ^:private ^:const max-sessions
  "Ledger bound. The oldest session is evicted past it."
  512)

;;; ===========================================================================
;;; git
;;; ---------------------------------------------------------------------------

(defn- git
  "Run git with `args` in `dir`. Returns trimmed stdout on exit 0, else nil.
   Never throws; a hung git is killed at `git-timeout-ms`."
  [dir & args]
  (try
    (when (and dir (.isDirectory (File. ^String dir)))
      (let [pb (doto (ProcessBuilder. ^java.util.List (into ["git" "-C" dir] args))
                 (.redirectErrorStream false)
                 (.redirectError (java.lang.ProcessBuilder$Redirect/DISCARD)))
            p  (.start pb)
            out (future (slurp (.getInputStream p)))]
        (if (.waitFor p git-timeout-ms TimeUnit/MILLISECONDS)
          (when (zero? (.exitValue p)) (str/trim @out))
          (do (.destroyForcibly p) nil))))
    (catch Exception _ nil)))

(defn- git-ok?
  "True when git `args` exits 0 in `dir`."
  [dir & args]
  (some? (apply git dir args)))

(defn repo-key
  "The absolute common git dir of the repository containing `dir` — shared by
   every worktree of one repo, so it names the REPO rather than a checkout.
   nil when `dir` is not inside a repository."
  [dir]
  (git dir "rev-parse" "--path-format=absolute" "--git-common-dir"))

;; git reads degrade to nil ("nothing known"), so a missing repo is [:maybe].
(m/=> repo-key [:=> [:cat :any] [:maybe :string]])
(m/=> summary [:=> [:cat [:sequential [:map {:closed false}]]] [:maybe :string]])

(defn- heads
  "The set of local branch names in the repo whose common dir is `common`."
  [common]
  (some->> (git common "for-each-ref" "--format=%(refname:short)" "refs/heads")
           str/split-lines
           (remove str/blank?)
           set))

(defn- worktrees
  "branch name -> worktree path, for every worktree with a branch checked out."
  [common]
  (->> (some-> (git common "worktree" "list" "--porcelain") (str/split #"\n\n"))
       (keep (fn [block]
               (let [lines (str/split-lines block)
                     path  (some #(when (str/starts-with? % "worktree ") (subs % 9)) lines)
                     ref   (some #(when (str/starts-with? % "branch refs/heads/") (subs % 18)) lines)]
                 (when (and path ref) [ref path]))))
       (into {})))

(defn- integration-refs
  "The integration refs that exist in the repo, local first."
  [common]
  (filterv #(git-ok? common "rev-parse" "--verify" "--quiet" (str % "^{commit}"))
           (concat (map #(str "refs/heads/" %) integration-branches)
                   (map #(str "refs/remotes/origin/" %) integration-branches))))

;;; ===========================================================================
;;; Detecting a branch-creating call
;;; ---------------------------------------------------------------------------

(def ^:private branch-noncreating-flags
  "Flags that make `git branch` list, delete, rename or inspect, not create."
  #{"-d" "-D" "--delete" "-m" "-M" "--move" "-c" "-C" "--copy" "-l" "--list"
    "-a" "--all" "-r" "--remotes" "-v" "-vv" "--verbose" "--show-current"
    "--contains" "--no-contains" "--merged" "--no-merged" "--points-at"
    "-u" "--set-upstream-to" "--unset-upstream" "--edit-description"
    "--format" "--sort" "--column" "--no-column"})

(defn- git-subcommand
  "[sub args] of a git token vector, skipping global options. nil if not git."
  [toks]
  (when (= "git" (last (str/split (or (first toks) "") #"/")))
    (loop [[t & more :as ts] (rest toks)]
      (cond
        (nil? t)                         nil
        (#{"-C" "-c" "--git-dir" "--work-tree"} t) (recur (rest more))
        (str/starts-with? t "-")         (recur more)
        :else                            [t (vec more)]))))

(defn- dash-C
  "The directory a `git -C <dir>` token vector targets, or nil."
  [toks]
  (second (drop-while #(not= "-C" %) toks)))

(defn creating-segment?
  "True when git token vector `toks` creates a branch or a worktree."
  [toks]
  (when-let [[sub args] (git-subcommand toks)]
    (let [flags (set (filter #(str/starts-with? % "-") args))]
      (case sub
        "worktree" (= "add" (first args))
        "checkout" (boolean (some flags ["-b" "-B" "--orphan"]))
        "switch"   (boolean (some flags ["-c" "-C" "--create" "--force-create" "--orphan"]))
        "branch"   (and (some #(not (str/starts-with? % "-")) args)
                        (not (some branch-noncreating-flags flags)))
        false))))

;; The body answers nil (when-let / and short-circuit) rather than false for
;; most non-creating inputs; callers use it as a predicate, so the contract
;; states the current truthy/nil behaviour.
(m/=> creating-segment? [:=> [:cat [:sequential :any]] [:maybe :boolean]])

(defn- resolve-dir
  "`d` resolved against `base` when relative."
  [base d]
  (let [f (File. ^String d)]
    (if (or (.isAbsolute f) (nil? base)) d (.getPath (File. ^String base ^String d)))))

(defn creation-dirs
  "The directories in which `event`'s tool call creates a branch or worktree —
   empty when it creates none. Follows `cd <dir>` segments and `git -C <dir>`,
   and treats Claude Code's EnterWorktree as creation in the event's cwd."
  [event]
  (let [cwd   (or (get-in event [:tool/input :working_directory])
                  (get-in event [:tool/input "working_directory"])
                  (:cwd event))
        tname (gm/normalize-tool-name (:tool/name event))
        cmd   (some #(let [v (get (:tool/input event) %)] (when (string? v) v))
                    [:command "command"])]
    (cond
      (= "enterworktree" tname) (if cwd [cwd] [])
      (nil? cmd)                []
      :else
      (loop [[toks & more] (gm/command-segments cmd) dir cwd acc []]
        (if (nil? toks)
          acc
          (cond
            (and (= "cd" (first toks)) (second toks))
            (recur more (resolve-dir dir (second toks)) acc)

            (creating-segment? toks)
            (recur more dir (conj acc (if-let [c (dash-C toks)] (resolve-dir dir c) dir)))

            :else (recur more dir acc)))))))

;; A segment can name no resolvable dir, so hits are [:maybe :string].
(m/=> creation-dirs [:=> [:cat [:map {:closed false}]] [:vector [:maybe :string]]])

(defn creation-hints
  "What `event`'s branch-creating call could have named its branch:
   `{:names #{...} :any? bool}`. For a shell command, the hints of every
   creating segment; for EnterWorktree, its `name` (as given and as
   `worktree-<name>`), or `:any? true` when it names none. Pure."
  [event]
  (let [in    (:tool/input event)
        tname (gm/normalize-tool-name (:tool/name event))
        cmd   (some #(let [v (get in %)] (when (string? v) v)) [:command "command"])]
    (if (= "enterworktree" tname)
      (let [n (some #(let [v (get in %)] (when (string? v) (str/trim v))) [:name "name"])]
        (if (str/blank? n)
          {:names #{} :any? true}
          {:names #{n (str "worktree-" n)} :any? false}))
      {:names (into #{}
                    (comp (filter creating-segment?) (mapcat attr/segment-hints))
                    (when cmd (gm/command-segments cmd)))
       :any?  false})))

(m/=> creation-hints [:=> [:cat [:map {:closed false}]]
                      [:map {:closed false} [:names [:set :string]] [:any? :boolean]]])

;;; ===========================================================================
;;; The session ledger
;;; ---------------------------------------------------------------------------

(defonce ^:private ledger*
  ;; session-id -> {:at epoch-ms
  ;;                :repos {common-dir {:created #{branch}
  ;;                                    :pending {:heads #{branch} :names #{hint} :any? bool}}}}
  (atom {}))

(defn- evict [m]
  (if (<= (count m) max-sessions)
    m
    (dissoc m (key (apply min-key (comp :at val) m)))))

(defn settle!
  "Resolve every pending creation of `session-id` against the repo's branches
   now: the new branches each one accounts for (`attr/attributed`) join that
   repo's `:created` set, and a pending creation that accounted for any is
   cleared. One that accounted for none stays pending, since its call may not
   have run yet. `cwd`, the settling event's working directory, narrows an
   unnamed creation (`:any?`) to the branch whose worktree contains it, so a
   co-tenant's new worktree in the same repo is never claimed. Returns nil."
  ([session-id] (settle! session-id nil))
  ([session-id cwd]
   (doseq [[common {:keys [pending]}] (get-in @ledger* [session-id :repos])
           :when pending]
     (when-let [now (heads common)]
       (let [scoped (cond-> pending (not (str/blank? (str cwd))) (assoc :within cwd))
             found  (attr/attributed scoped (remove (:heads pending) now) (worktrees common))]
         (when (seq found)
           (swap! ledger* update-in [session-id :repos common]
                  #(-> % (update :created (fnil into #{}) found) (dissoc :pending)))))))
   nil))

(defn observe!
  "At :pre-tool of a branch-creating call, settle the session's earlier
   creations, then record a pending creation for every repo the call branches
   in: the repo's branches before the call and the call's `creation-hints`.
   A creation already pending in that repo keeps its earlier snapshot and
   gains the new hints. Returns the repo keys recorded."
  [event]
  (let [sid (:session/id event)]
    (if (or (str/blank? sid) (not= :pre-tool (:guard/phase event)))
      []
      (let [dirs (distinct (creation-dirs event))]
        (when (seq dirs) (settle! sid))
        (let [{:keys [names any?]} (when (seq dirs) (creation-hints event))]
          (into []
                (keep (fn [dir]
                        (when-let [common (repo-key dir)]
                          (when-let [hs (or (get-in @ledger* [sid :repos common :pending :heads])
                                            (heads common))]
                            (swap! ledger*
                                   #(evict (-> %
                                               (update-in [sid :repos common :pending]
                                                          (fn [p]
                                                            {:heads hs
                                                             :names (into (set (:names p)) names)
                                                             :any?  (boolean (or (:any? p) any?))}))
                                               (assoc-in [sid :at] (System/currentTimeMillis)))))
                            common))))
                dirs))))))

(defn session-repos
  "The repos `session-id` branched in: common dir -> `{:created #{branch}
   :pending {...}}`."
  [session-id]
  (get-in @ledger* [session-id :repos]))

(defn forget!
  "Drop a session's ledger entry. Returns nil."
  [session-id]
  (swap! ledger* dissoc session-id)
  nil)

;;; ===========================================================================
;;; Judging at :stop
;;; ---------------------------------------------------------------------------

(defn- repo-label [common]
  (let [f (File. ^String common)]
    (if (= ".git" (.getName f)) (.getParent f) common)))

(defn- commits?
  "False when `branch`'s reflog shows only its creation (it never received a
   commit of its own); true otherwise, including when the reflog is unread."
  [common branch]
  (if-let [log (git common "reflog" "show" "--format=%H" (str "refs/heads/" branch) "--")]
    (< 1 (count (remove str/blank? (str/split-lines log))))
    true))

(def wait-key
  "Branch config key marking a branch IN FLIGHT: its PR waits on CI, or a live
   worker (subagent, armed watcher) still holds it. Distinct from `hive-keep`,
   which is for a branch that must outlive the session (human review). A
   branch carrying either is not judged at Stop, so a session waiting on CI
   is not refused at every turn end.
   Clear it when the wait ends: `git config --unset branch.<b>.hive-wait`."
  "hive-wait")

(defn- judge-branch
  "The unfinished-branch record for `branch`, or nil when it is explicitly
   kept (`hive-keep`) or marked in flight (`wait-key`). `:state` is
   `attr/branch-state` of the facts read here."
  [common targets wts branch]
  (let [marked? (fn [k] (not (str/blank? (git common "config" "--get" (str "branch." branch "." k)))))]
    (when-not (or (marked? "hive-keep") (marked? wait-key))
      (let [ref         (str "refs/heads/" branch)
            merged-into (some #(when (git-ok? common "merge-base" "--is-ancestor" ref %) %)
                              targets)
            wt          (get wts branch)
            dirty?      (boolean (and wt (not (str/blank? (git wt "status" "--porcelain")))))
            ahead       (when-let [t (and (not merged-into) (first targets))]
                          (git common "rev-list" "--count" (str t ".." ref)))
            state       (attr/branch-state {:merged-into merged-into
                                            :worktree    wt
                                            :commits?    (or (nil? merged-into)
                                                             (commits? common branch))})]
        {:repo        (repo-label common)
         :branch      branch
         :state       state
         :merged-into (when (= :merged-not-deleted state) merged-into)
         :ahead       ahead
         :worktree    wt
         :dirty?      dirty?}))))

(defn unfinished
  "Every branch `session-id`'s own calls created (settled against `cwd`) that
   still exists, is not explicitly kept, and whose worktree is not a live
   ling's cwd (`ling-owned`). Other sessions' branches are never attributed."
  ([session-id] (unfinished session-id nil))
  ([session-id cwd]
   (settle! session-id cwd)
   (ling-owned/remove-owned
    (into []
          (mapcat (fn [[common {:keys [created]}]]
                    (when (seq created)
                      (let [now (set (heads common)) targets (integration-refs common) wts (worktrees common)]
                        (keep #(judge-branch common targets wts %) (sort (filter now created)))))))
          (session-repos session-id))
    (ling-owned/*live-ling-cwds*))))

(defn summary "Human text naming each unfinished branch; see `attr/summary`." [& args] (apply attr/summary args))

(defn- pending? [sid]
  (some (comp some? :pending val) (session-repos sid)))

(defn enrich
  "Guard-seam enricher. At :pre-tool, settle pending creations and record
   the ones this call is about to make; at :post-tool, settle. Settling reads
   the event's :cwd (see `settle!`). At :stop, attach
   `:git/unfinished-branches` and `:git/unfinished-summary`.
   Returns the (possibly enriched) event. Total."
  [event]
  (try
    (let [sid (:session/id event)]
      (case (:guard/phase event)
        :pre-tool  (do (when (and (not (str/blank? sid)) (pending? sid)) (settle! sid (:cwd event)))
                       (observe! event)
                       event)
        :post-tool (do (when (and (not (str/blank? sid)) (pending? sid)) (settle! sid (:cwd event)))
                       event)
        :stop      (let [recs (when-not (str/blank? sid) (unfinished sid (:cwd event)))]
                     (if (seq recs)
                       (assoc event
                              :git/unfinished-branches recs
                              :git/unfinished-summary (summary recs))
                       event))
        event))
    (catch Exception e
      (log/warn e "guard: branch-lifecycle enrichment failed; event judged unenriched")
      event)))

;;; ===========================================================================
;;; Predicate
;;; ---------------------------------------------------------------------------

(defn- pred-unfinished-branches
  "True when the event carries unfinished branches. Pure: reads only the data
   `enrich` attached."
  [event _match-spec]
  (boolean (seq (:git/unfinished-branches event))))

(defn- pred-creates-branch
  "True when the event's tool call creates a branch or worktree. Pure: parses
   the tool input, touches no repository."
  [event _match-spec]
  (boolean (seq (creation-dirs event))))

(defn register-preds!
  "Register this namespace's predicates. Idempotent."
  []
  (gm/register-pred! :pred/unfinished-branches #'pred-unfinished-branches)
  (gm/register-pred! :pred/creates-branch #'pred-creates-branch))

(register-preds!)
