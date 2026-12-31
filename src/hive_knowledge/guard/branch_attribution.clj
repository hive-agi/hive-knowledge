;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.branch-attribution
  "Which new branches a session's own branch-creating call made, and what
   state an unfinished branch is in. Pure: the git reads happen in
   `hive-knowledge.guard.branch-lifecycle`, which hands plain data here.

     segment-hints  the names a creating git segment could have given its
                    branch or worktree
     attributed     the new branches a pending creation accounts for
     branch-state   :unmerged | :in-flight | :merged-not-deleted"
  (:require [clojure.string :as str]
            [malli.core :as m]))

(defn- basename
  "The last path component of `s`, trailing slashes ignored; nil for blank."
  [s]
  (let [t (loop [t (str s)]
            (if (str/ends-with? t "/") (recur (subs t 0 (dec (count t)))) t))]
    (when-not (str/blank? t)
      (if-let [i (str/last-index-of t "/")] (subs t (inc i)) t))))

(defn- inside?
  "True when directory `dir` is worktree path `wt` or lies beneath it,
   compared by path segment (so /r/wt/a2 is not inside /r/wt/a). nil-safe:
   false when either is blank. Pure path arithmetic; touches no disk."
  [dir wt]
  (boolean
   (when-not (or (str/blank? (str dir)) (str/blank? (str wt)))
     (let [p (fn [s] (.normalize (.toAbsolutePath (java.nio.file.Paths/get (str s) (make-array String 0)))))]
       (.startsWith ^java.nio.file.Path (p dir) ^java.nio.file.Path (p wt))))))

(defn segment-hints
  "The set of names a creating git token vector `toks` could have given the
   branch or worktree it makes: every non-flag token after `git`, verbatim
   and as a path basename. Over-inclusive by design; it only ever narrows
   which NEW branches are attributed. Pure; nil-safe."
  [toks]
  (into #{}
        (comp (remove #(str/starts-with? % "-"))
              (mapcat (juxt identity basename))
              (remove str/blank?))
        (rest toks)))

(m/=> segment-hints [:=> [:cat [:sequential :any]] [:set :string]])

(defn attributed
  "The sorted vector of branches in `new-branches` that a pending creation
   `{:names #{...} :any? bool :within cwd?}` accounts for. A branch is
   attributed when its name is a hint, when the basename of its worktree path
   (`wts`, branch -> path) is a hint, or when `:any?` holds (a creation whose
   name is unknown) AND its worktree contains `:within`.

   An unnamed creation without `:within` accounts for no branch: it stays
   pending until a settle that knows the session's cwd. Pure."
  [{:keys [names any? within]} new-branches wts]
  (let [names (set names)]
    (vec (sort (filter (fn [b]
                         (or (and any? (inside? within (get wts b)))
                             (contains? names b)
                             (contains? names (basename (get wts b)))))
                       new-branches)))))

(m/=> attributed [:=> [:cat [:maybe [:map {:closed false}]] [:sequential :string] [:map-of :string :any]] [:vector :string]])

(defn branch-state
  "The state of an unfinished branch from the facts read about it:
   `:merged-into` (an integration ref it is reachable from, or nil),
   `:worktree` (its checked-out path, or nil) and `:commits?` (false only when
   the branch provably never received a commit of its own).

   Not reachable: `:unmerged`. Reachable with a live worktree and no commits:
   `:in-flight`, because a fresh branch equals its base and is not merged
   work. Otherwise `:merged-not-deleted`. Pure."
  [{:keys [merged-into worktree commits?]}]
  (cond
    (not merged-into)                 :unmerged
    (and worktree (false? commits?))  :in-flight
    :else                             :merged-not-deleted))

(m/=> branch-state [:=> [:cat [:map {:closed false}]] [:enum :unmerged :in-flight :merged-not-deleted]])

(def wait-hint
  "How a session says a listed branch is in flight rather than abandoned, and
   what to do with one it did not create. Appended to every summary."
  (str "A branch whose PR waits on CI, or that a live subagent or armed watcher still holds, is in flight: "
       "mark it with git config branch.<branch>.hive-wait \"<what it waits on>\" and unset it when the wait ends. "
       "Only branches this session's own calls created are listed; if one is not yours, do not merge or delete it: "
       "leave it alone and report it."))

(defn summary
  "Human text naming each unfinished-branch record in `records` and what
   finishing it takes, ending with `wait-hint`; nil when there are none. Pure."
  [records]
  (when (seq records)
    (str "Unfinished branches this session created:\n"
         (str/join "\n"
                   (for [{:keys [repo branch state merged-into ahead worktree dirty?]} records]
                     (str "  - " repo " :: " branch
                          (case state
                            :unmerged (str ": NOT merged into main/master/staging"
                                           (when ahead (str " (" ahead " commit(s) ahead)")))
                            :in-flight ": no commits yet (in flight); commit and merge it, or remove the worktree and delete the branch"
                            :merged-not-deleted (str ": merged into " merged-into
                                                     ", but the branch still exists")
                            "")
                          (when worktree
                            (str "; worktree " worktree (when dirty? " has UNCOMMITTED changes"))))))
         "\n" wait-hint)))

(m/=> summary [:=> [:cat [:sequential [:map {:closed false}]]] [:maybe :string]])
