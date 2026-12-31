;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.agent-scope
  "Agent-scoped guard predicates: rules that hold for a spawned agent (a ling)
   and not for the coordinator or a human session.

     :pred/by-agent
       True when `judged-agent?` holds (a ling-marked event, or a non-blank
       `:agent/id` that does NOT full-match `:match/agent-allow-re`), AND the
       predicate named by `:match/and-pred` holds for the same event and
       match spec.

     :pred/by-worker-agent
       `:pred/by-agent` narrowed by one exclusion: a judged agent whose
       `:agent/id` FULL-matches `:match/agent-lead-re` is NOT a worker, so the
       rule does not fire for it. This is the seam that lets a lead convert
       its own plan (`kanban plan-to-kanban`) while a worker still cannot mint
       a card (`kanban create`). The lead's identity is a separate key because
       `judged-agent?` answers true for every ling-marked event and fails
       closed, so `:match/agent-allow-re` cannot name exactly the leads.

     :pred/git-switch-in-main-checkout
       True when the event's shell command runs `git checkout` or
       `git switch` (the SUBCOMMAND position, after `-C dir` / `-c k=v` /
       flags) in a directory whose nearest `.git` is a DIRECTORY, i.e. a
       repository's main checkout rather than a linked worktree. The
       directory is the segment's `-C` argument, else the last preceding
       `cd`, else the event's `:cwd`.

   Both are total: a missing allow pattern, an unparseable regex, an unknown
   inner predicate, a missing directory or an unreadable filesystem match
   nothing rather than throwing."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.agent-judge :as agent-judge]
            [malli.core :as m]))

(def Event
  "A GuardEvent, judged on data the harness stamped onto it."
  (m/schema [:map {:closed false}]))

(def MatchSpec
  "The `:match/*` map of a GuardRule."
  (m/schema [:map {:closed false}]))

;;; --- :pred/by-agent ---------------------------------------------------------

(defn judged-agent? "True when `event` comes from an agent `:match/agent-allow-re` does not
   exempt; see `hive-knowledge.guard.agent-judge/judged-agent?` for the
   contract (ling markers without an id fail CLOSED)." [& args] (apply agent-judge/judged-agent? args))

(defn- inner-holds?
  "True when the registered predicate named by `:match/and-pred` holds for
   `event` under `match-spec`. Absent, unknown or self-referential: false."
  [event match-spec]
  (let [k (:match/and-pred match-spec)]
    (boolean
     (and (keyword? k)
          (not= :pred/by-agent k)
          (contains? (gm/registered-preds) k)
          (try (gm/matches? {:rule/match (-> match-spec
                                             (dissoc :match/tool :match/tool-pattern
                                                     :match/input-pattern)
                                             (assoc :match/pred k))}
                            event)
               (catch Exception _inner-pred-threw false))))))

(defn pred-by-agent
  "`:pred/by-agent`: a judged agent AND `:match/and-pred` holds."
  [event match-spec]
  (and (judged-agent? event match-spec)
       (inner-holds? event match-spec)))

(m/=> pred-by-agent [:=> [:cat Event MatchSpec] :boolean])
(m/=> judged-agent? [:=> [:cat Event MatchSpec] :boolean])

;;; --- :pred/by-worker-agent ------------------------------------------------

(defn planning-lead?
  "True when the event's `:agent/id` FULL-matches the rule's
   `:match/agent-lead-re`.

   A separate key, and not `:match/agent-allow-re`, because the two are read
   for different questions. The allow pattern is read by `judged-agent?`, which
   answers TRUE for any `ling-marked?` event (a positive `:ling/depth`, a
   `:ling/credential?`) whatever `:agent/id` says, and fails CLOSED there
   rather than consulting the pattern. A headless ling is always ling-marked,
   so widening the allow pattern would admit every ling or none, never exactly
   the leads.

   An absent, blank or unparseable pattern answers false, so a rule that names
   no lead pattern judges every agent as a worker and its deny stands: the
   safe default for a rule written before leads existed. Pure and total."
  [event match-spec]
  (let [lead (when-let [p (:match/agent-lead-re match-spec)]
               (try (re-pattern p) (catch Exception _unparseable-lead-re nil)))
        id   (:agent/id event)]
    (boolean (and lead
                  (string? id)
                  (not (str/blank? id))
                  (re-matches lead id)))))

(m/=> planning-lead? [:=> [:cat Event MatchSpec] :boolean])

(defn pred-by-worker-agent
  "`:pred/by-worker-agent`: a judged agent that is NOT a planning lead, AND
   `:match/and-pred` holds.

   The distinction this exists to draw, and why it is not a tightening of
   :pred/by-agent.

   `kanban create` mints a card out of nothing. That stays coordinator-only for
   every ling: a swarm of lings minting their own cards is what put 57
   plan-step cards on the board in the 2026-09-30 sweep.

   `kanban plan-to-kanban` is a different act. It converts a `type=plan` memory
   the caller already wrote down into that plan's own steps: bounded by the
   plan, every step and dependency reviewable before the conversion ran.

   Denying the two together deadlocked the SAA loop this card exists to build
   (an earlier design decision, measured 2026-11-28 in entry
   20261127213909-7e726786): a lead could write its plan memory and then
   neither convert it nor `swarm dag start` it, because a dag refuses a plan
   with no linked cards. No lead could run Alice's loop at all.

   So the split is by VERB: this predicate keeps the deny for a worker, and a
   sibling rule on the same verb names :match/agent-lead-re to let a lead
   through. A resolvable lead is never judged a worker here, whatever its own
   brief says. Pure and total."
  [event match-spec]
  (and (judged-agent? event match-spec)
       (not (planning-lead? event match-spec))
       (inner-holds? event match-spec)))

(m/=> pred-by-worker-agent [:=> [:cat Event MatchSpec] :boolean])

;;; --- :pred/git-switch-in-main-checkout ---------------------------------------

(def ^:private switch-subcommands #{"checkout" "switch"})

(def ^:private git-options-with-value
  #{"-c" "--git-dir" "--work-tree" "--namespace" "--exec-path"})

(defn- git-invocation
  "For a token vector headed by git: {:subcommand s :dir d}. Global options
   before the subcommand are skipped; `-C dir` is kept as `:dir`."
  [toks]
  (loop [[t & more] (rest toks) dir nil]
    (cond
      (nil? t)                     {:subcommand nil :dir dir}
      (= "-C" t)                   (recur (rest more) (first more))
      (git-options-with-value t)   (recur (rest more) dir)
      (str/starts-with? t "-")     (recur more dir)
      :else                        {:subcommand t :dir dir})))

(defn- resolve-dir
  "`d` resolved against `base`. Blank `d` is `base`; a relative `d` with no
   base is nil."
  [base d]
  (cond
    (str/blank? d)            base
    (.isAbsolute (io/file d)) d
    (str/blank? base)         nil
    :else                     (str (io/file base d))))

(defn- head-basename [toks]
  (let [h (or (first toks) "")]
    (if (str/includes? h "/") (last (str/split h #"/")) h)))

(defn switch-dirs
  "The directories in which `command` runs `git checkout` / `git switch`,
   starting from `cwd` and following `cd` segments in order. A directory that
   cannot be resolved is nil. Pure."
  [command cwd]
  (:hits
   (reduce (fn [{:keys [dir] :as acc} toks]
             (case (head-basename toks)
               "cd"  (assoc acc :dir (resolve-dir dir (second toks)))
               "git" (let [{:keys [subcommand] d :dir} (git-invocation toks)]
                       (if (switch-subcommands subcommand)
                         (update acc :hits conj (resolve-dir dir d))
                         acc))
               acc))
           {:dir cwd :hits []}
           (gm/tokenize (or command "")))))

(m/=> switch-dirs [:=> [:cat :any :any] [:vector [:maybe :string]]])

(defn main-checkout?
  "True when the nearest `.git` at or above `dir` is a DIRECTORY (a main
   checkout). A linked worktree's `.git` is a file. nil or unreadable: false."
  [dir]
  (boolean
   (try
     (loop [f (some-> dir io/file .getAbsoluteFile)]
       (when f
         (let [g (io/file f ".git")]
           (cond
             (.isDirectory g) true
             (.exists g)      false
             :else            (recur (.getParentFile f))))))
     (catch Exception _unreadable-path false))))

(m/=> main-checkout? [:=> [:cat :any] :boolean])

(defn- command-of [event]
  (let [in (:tool/input event)]
    (some #(let [v (get in %)] (when (string? v) v))
          [:command "command" :cmd "cmd"])))

(defn pred-git-switch-in-main-checkout
  "`:pred/git-switch-in-main-checkout`: see the namespace docstring."
  [event _match-spec]
  (boolean (some main-checkout? (switch-dirs (command-of event) (:cwd event)))))

(m/=> pred-git-switch-in-main-checkout [:=> [:cat Event MatchSpec] :boolean])

;;; --- registration -----------------------------------------------------------

(defn register-preds!
  "Install this namespace's predicates in the guard registry. Idempotent."
  []
  (gm/register-pred! :pred/by-agent #'pred-by-agent)
  (gm/register-pred! :pred/by-worker-agent #'pred-by-worker-agent)
  (gm/register-pred! :pred/git-switch-in-main-checkout #'pred-git-switch-in-main-checkout))

(register-preds!)
