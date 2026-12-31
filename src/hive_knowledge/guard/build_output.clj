;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.build-output
  "Read-only Stop inventory of regenerable build output in merged session worktrees.
   Decisions are pure; the boundary supplies branch and filesystem facts. No
   path here is ever deleted. The broader idle/finished-session policy needs
   a reliable ownership and liveness signal before it can be enforced."
  (:require [clojure.string :as str]
            [hive-knowledge.guard.branch-lifecycle :as branch]
            [hive-guard.core.match :as gm]
            [malli.core :as m]
            [taoensso.timbre :as log])
  (:import (java.io File)
           (java.lang ProcessHandle)
           (java.nio.file Files LinkOption Path)))

(def build-directories
  "Only direct children of a worktree; never recurse looking for arbitrary
   directories with these names inside source trees."
  ["target" ".cpcache" "classes" ".shadow-cljs" "node_modules" "zig-out"])

(def minimum-bytes (* 100 1024 1024))

(def low-disk-free-bytes
  "Free space on a session worktree's filesystem below which the drive counts
   as filling up (10 GiB)."
  (* 10 1024 1024 1024))

(def low-disk-minimum-bytes
  "Size bar for stale output while the disk is low (10 MiB): the same safe
   carve-outs apply, only smaller regenerable directories now count."
  (* 10 1024 1024))

(defn low-disk?
  "True when `free-bytes` is a number under `low-disk-free-bytes`. An unknown
   (nil) free space is not low: uncertainty never lowers the bar."
  [free-bytes]
  (and (number? free-bytes) (< free-bytes low-disk-free-bytes)))

(m/=> low-disk? [:=> [:cat :any] :boolean])

(defn stale-output
  "Pure verdict over {:worktrees [{:path :branch :state :locked? :active?
   :outputs [{:path :name :bytes :age-ms :tracked? :untracked?}]}]
   :disk {:free-bytes n}}.
   Only large, untracked, inactive output in a MERGED worktree is stale.
   Unknown state, active/locked worktrees and tracked output are never flagged.
   Age is reported, not used as a proxy for branch or process liveness.
   Probe errors take precedence over findings: uncertainty is never a clean allow.
   Low free disk (`low-disk?`) lowers the size bar from `minimum-bytes` to
   `low-disk-minimum-bytes`: the same safe-to-flag output, smaller dirs count.
   An absent or unknown :disk keeps the normal bar. A given :disk is echoed in
   the result so the report can state the free space."
  [{:keys [worktrees probe-errors disk]}]
  (let [threshold (if (low-disk? (:free-bytes disk)) low-disk-minimum-bytes minimum-bytes)
        stale (->> worktrees
                   (filter #(and (= :merged-not-deleted (:state %))
                                 (false? (:locked? %)) (false? (:active? %))))
                   (mapcat (fn [{:keys [path branch outputs]}]
                             (for [{:keys [name bytes tracked? untracked?] :as output} outputs
                                   :when (and (some #{name} build-directories)
                                              (number? bytes) (<= threshold bytes)
                                              (false? tracked?) (true? untracked?))]
                               (select-keys (assoc output :worktree path :branch branch
                                                   :reason :merged-branch-build-output)
                                            [:worktree :branch :path :name :bytes :age-ms
                                             :size-truncated? :untracked? :reason]))))
                   (sort-by (juxt :worktree :name)) vec)]
    (cond-> {:verdict (cond (seq probe-errors) :could-not-look
                            (seq stale) :block
                            :else :allow)
             :stale stale :probe-errors (vec probe-errors)}
      (number? (:free-bytes disk)) (assoc :disk {:free-bytes (:free-bytes disk)}))))

;; The inventory is whatever the probes found; only the verdict and the two
;; vectors are this namespace's promise.
(m/=> stale-output
      [:=> [:cat [:map {:closed false}]]
       [:map {:closed false}
        [:verdict [:enum :allow :block :could-not-look]]
        [:stale [:vector [:map {:closed false}]]]
        [:probe-errors [:vector [:map {:closed false}]]]]])

(defn- directory-bytes
  "Count ordinary files only, without following symlinks (including symlinked
   directories). Throws on an unreadable tree; caller then omits that output.
   At most 10000 entries and 16 levels are visited; truncated bytes are a lower bound."
  [^File root]
  (let [max-entries 10000
        max-depth 16]
    (with-open [paths (Files/walk (.toPath root) max-depth
                                  (make-array java.nio.file.FileVisitOption 0))]
      (let [entries (vec (take (inc max-entries) (iterator-seq (.iterator paths))))
            counted (take max-entries entries)
            bytes (reduce (fn [total ^Path p]
                            (if (Files/isRegularFile p (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
                              (+ total (Files/size p)) total))
                          0 counted)
            depth-truncated? (some (fn [^Path p]
                                     (and (= max-depth (.getNameCount (.relativize (.toPath root) p)))
                                          (Files/isDirectory p (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))))
                                   counted)]
        {:bytes bytes :size-truncated? (boolean (or (> (count entries) max-entries)
                                                      depth-truncated?))}))))

(defn filesystem-outputs
  "Inventory known direct-child build directories. `tracked?` is conservative:
   the caller must supply a git status probe; an unknown status is not safe to
   recommend removing. Does not follow symlinks or mutate the filesystem.
   Probe failures are returned as entries so they cannot masquerade as empty output."
  [path tracked? now-ms]
  (into []
        (keep (fn [name]
                (let [f (File. ^String path ^String name)]
                  (when (and (.isDirectory f) (not (Files/isSymbolicLink (.toPath f))))
                    (try
                      (let [size (directory-bytes f)
                            tracked (tracked? path name)]
                        (if (nil? tracked)
                          {:probe-error :tracked-unknown :worktree path :path (.getAbsolutePath f)}
                          (merge {:path (.getAbsolutePath f) :name name
                                  :age-ms (max 0 (- now-ms (.lastModified f)))
                                  :tracked? tracked :untracked? (false? tracked)} size)))
                      (catch Exception e
                        {:probe-error :filesystem-unreadable :worktree path
                         :path (.getAbsolutePath f) :detail (.getMessage e)}))))))
        build-directories))

(defn inspect
  "Boundary over injected read-only probes. `:worktrees` returns session-owned
   branch records (branch-lifecycle/unfinished), `:outputs` inventories dirs,
   `:tracked?` returns false ONLY after git proves no tracked files in the dir,
   `:locked?` and `:active?` are liveness probes, and the optional `:free-bytes`
   (path -> bytes or nil) reports free disk on the worktree's filesystem; the
   smallest answer over the inspected worktrees becomes the verdict's :disk.
   Unknown probe outcomes are reported as could-not-look rather than guessed
   safe or stale; an unknown free space simply keeps the normal size bar."
  [ports session-id]
  (let [{:keys [worktrees outputs tracked? locked? active? now-ms free-bytes]} ports]
    (try
      (let [records (worktrees session-id)]
        (if (nil? records)
          (stale-output {:probe-errors [{:probe-error :worktrees-unknown :worktree nil}]})
          (let [inspected (for [{:keys [worktree branch state]} records
                                :when (and worktree (= state :merged-not-deleted))]
                            (try
                              (let [locked (locked? worktree)
                                    active (active? worktree)]
                                (if (or (nil? locked) (nil? active))
                                  {:error {:probe-error :liveness-unknown :worktree worktree}}
                                  (if (or locked active)
                                    {:worktree {:path worktree :branch branch :state state
                                                :locked? locked :active? active :outputs []}}
                                    (let [found (outputs worktree tracked? (now-ms))]
                                      (if (nil? found)
                                        {:error {:probe-error :outputs-unknown :worktree worktree}}
                                        {:worktree {:path worktree :branch branch :state state
                                                    :locked? locked :active? active
                                                    :outputs (remove :probe-error found)}
                                         :free (when free-bytes (free-bytes worktree))
                                         :errors (filter :probe-error found)})))))
                              (catch Exception e
                                {:error {:probe-error :probe-failed :worktree worktree
                                         :detail (.getMessage e)}})))
                inspected (doall inspected)
                frees (filter number? (keep :free inspected))]
            (stale-output {:worktrees (keep :worktree inspected)
                           :disk (when (seq frees) {:free-bytes (apply min frees)})
                           :probe-errors (concat (keep :error inspected)
                                                 (mapcat :errors inspected))}))))
      (catch Exception e
        (stale-output {:probe-errors [{:probe-error :worktrees-failed :worktree nil
                                      :detail (.getMessage e)}]})))))

(defn- git-output
  "Bounded git read; drain stdout concurrently so large worktree listings
   cannot fill a pipe while waitFor waits for the child to exit.
   Nil means git could not look; never reinterpret it as an empty listing."
  [path & args]
  (let [p (try
            (.start (doto (ProcessBuilder. ^java.util.List (into ["git" "-C" path] args))
                      (.redirectError java.lang.ProcessBuilder$Redirect/DISCARD)))
            (catch java.io.IOException _ nil))]
    (when p
      (let [out (future (slurp (.getInputStream p)))]
        (try
          (when (.waitFor p 3 java.util.concurrent.TimeUnit/SECONDS)
            (when (zero? (.exitValue p))
              (let [s (deref out 1000 ::timed-out)]
                (when-not (= ::timed-out s) s))))
          (catch InterruptedException _
            (.destroyForcibly p)
            (.interrupt (Thread/currentThread))
            nil)
          (finally
            (future-cancel out)
            (.destroyForcibly p)
            (doseq [stream [(.getInputStream p) (.getErrorStream p) (.getOutputStream p)]]
              (try (.close stream) (catch java.io.IOException _ nil)))))))))

(defn- free-disk-bytes
  "Usable bytes on the filesystem holding directory `path`, or nil when the
   path is not a readable directory (a missing path reports 0 to the JVM,
   which would read as a full disk)."
  [^String path]
  (let [f (File. path)]
    (when (.isDirectory f) (.getUsableSpace f))))

(defn default-ports
  "Production probes. An unreadable git/process state is treated as active or
   tracked. This is read-only and does not register a rule on the live guard.
   `:free-bytes` reports usable space on the worktree's filesystem (nil when
   unreadable, which keeps the normal size bar)."
  []
  {:worktrees branch/unfinished
   :outputs filesystem-outputs
   :now-ms #(System/currentTimeMillis)
   :free-bytes free-disk-bytes
   :tracked? (fn [path name]
               (let [s (git-output path "ls-files" "--" name)]
                 (when (some? s) (not (empty? s)))))
   :locked? (fn [path]
              (let [s (git-output path "worktree" "list" "--porcelain")]
                (when s
                  (some (fn [block]
                          (when (= (str "worktree " path) (first (clojure.string/split-lines block)))
                            (boolean (some #(clojure.string/starts-with? % "locked")
                                           (clojure.string/split-lines block)))))
                        (clojure.string/split s #"\n\n")))))
   :active? (fn [path]
              (try
                (with-open [ps (ProcessHandle/allProcesses)]
                  (boolean
                   (some (fn [^ProcessHandle p]
                           (let [info (.info p)
                                 cmd (.orElse (.commandLine info) "")]
                             (and (some #(clojure.string/includes? cmd %) ["cargo" "rustc" "java" "zig" "node"])
                                  (clojure.string/includes? cmd path))))
                         (iterator-seq (.iterator ps)))))
                (catch Exception _ true)))})

(defn rm-command
  "The exact, single-quoted shell command that removes build directory `path`.
   Pure. It is ADVICE in a verdict's text: this namespace never runs it."
  [path]
  (str "rm -rf -- '" (str/replace (str path) "'" "'\\''") "'"))

(m/=> rm-command [:=> [:cat :any] :string])

(defn- mib [bytes] (quot (long bytes) (* 1024 1024)))

(defn summary
  "Human text for the :block case: one line per stale directory naming its
   worktree, size (a lower bound when the walk was truncated) and the exact
   `rm-command`, then the free disk when known. Pure. nil without findings."
  [{:keys [stale disk]}]
  (when (seq stale)
    (str/join
     "\n"
     (concat
      (for [{:keys [worktree name bytes size-truncated? path]} stale]
        (str "  - " worktree " :: " name " "
             (when size-truncated? ">= ") (mib bytes) " MiB  ->  " (rm-command path)))
      (when (number? (:free-bytes disk))
        [(str "  free disk: " (mib (:free-bytes disk)) " MiB"
              (when (low-disk? (:free-bytes disk))
                " (LOW: smaller build output is flagged too)"))])))))

(m/=> summary [:=> [:cat [:map {:closed false}]] [:maybe :string]])

(defn- probe-summary
  "Human text naming each probe error behind a :could-not-look verdict."
  [probe-errors]
  (str/join "\n" (for [{:keys [probe-error worktree detail]} probe-errors]
                   (str "  - " (or worktree "?") " :: " (name probe-error)
                        (when detail (str " (" detail ")"))))))

(defn enrich
  "Guard-seam enricher. At :stop, inspect the session's merged worktrees
   through `inspect` over the injected `ports` (default: `default-ports`) and
   attach `:build/stale-output` and `:build/stale-summary` on :block, or
   `:build/could-not-look` and `:build/probe-summary` when a probe failed.
   Any other phase, a blank session id or an :allow leaves the event as it
   was. Read-only and total: a throwing probe degrades to the unenriched
   event, never to a refusal."
  ([event] (enrich event (default-ports)))
  ([event ports]
   (try
     (let [sid (:session/id event)]
       (if (or (not= :stop (:guard/phase event)) (str/blank? sid))
         event
         (let [{:keys [verdict stale probe-errors disk] :as result} (inspect ports sid)]
           (case verdict
             :block (assoc event
                           :build/stale-output stale
                           :build/stale-summary (summary result))
             :could-not-look (assoc event
                                    :build/could-not-look probe-errors
                                    :build/probe-summary (probe-summary probe-errors))
             event))))
     (catch Exception e
       (log/warn e "guard: build-output enrichment failed; event judged unenriched")
       event))))

(defn- pred-stale-build-output
  "True when the event carries stale build output. Pure: reads only the data
   `enrich` attached."
  [event _match-spec]
  (boolean (seq (:build/stale-output event))))

(defn- pred-build-output-unknown
  "True when the Stop inventory could not look. Pure: reads only what `enrich`
   attached. Meant for a :warn rule, never a block."
  [event _match-spec]
  (boolean (seq (:build/could-not-look event))))

(defn register-preds!
  "Register this namespace's predicates. Idempotent."
  []
  (gm/register-pred! :pred/stale-build-output #'pred-stale-build-output)
  (gm/register-pred! :pred/build-output-unknown #'pred-build-output-unknown))

(register-preds!)