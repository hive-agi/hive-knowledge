;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.idle-on-human
  "`:guard/coordinator-idle-on-human`: a COORDINATOR's ending turn asks the
   human for input in its final text, and the turn raised no hive ask. Alice,
   2026-11-27 (\"if agents need input like [that] ... tell them to use hive-ask
   to ask me instead of being idle\"); an earlier design decision,
   an earlier bug report, design 20261127183850-50fc5bca.

   This is `:guard/question-at-stop-use-ask` narrowed to coordinators, given a
   human-directed reading of the text, and escalated warn -> deny later. It
   reuses that namespace's detector plumbing verbatim rather than restating it:

     `q/strip-quoted`      the parts of a text that are not the agent speaking
     `q/needs-input-re`    a line-anchored \"needs input:\" directive
     `q/ask-call?`         AskUserQuestion, swarm hivemind ask / ask / ss ask,
                           a hivemind_ask tool, an unparsed {:raw json} input
     `q/prompt-asks?`      the human's prompt asked, so the text is an ANSWER
     `q/ITurnSource`, `q/ending-turn`, `q/event-turn-source`,
     `q/claude-transcript-source`, `q/default-source`, `q/static-turn-source`
     `q/shadow?`           a rule block that does not say is in shadow mode

   `hive-guard.coordinator-idle/coordinator-caller?` is the authority on WHO
   acts (a ling has `:ling/depth` or `:ling/credential?` and is never a
   coordinator), so \"is this lane a coordinator\" is not re-derived here.

   Three strata:

     PURE    `human-ask-in` (the detector), `human-ask-without-ask`,
             `pred-idle-on-human`: read only their arguments. The predicate
             reads `:turn/idle-on-human`, a fact the enricher attached; it never
             touches the transcript, the registry or the clock.
     PORT    the ending turn, through `q/ITurnSource`.
     EFFECT  `enrich`, at :stop only: asks the source for the ending turn and
             attaches `:turn/idle-on-human` when the turn asks the human
             WITHOUT having raised an ask.

   NEVER FIRES when the turn raised an ask (`ask-call?`), when the human's own
   prompt asked (an answer is not an ask), when the ask-shaped line sits inside
   fenced code, inline code or a blockquote, on a Stop that is already a
   re-entry after a block (`:stop/hook-active?`, so an escalation to :deny
   blocks ONCE and never loops), or for an event `coordinator-caller?` denies
   is a coordinator's.

   SHADOW FIRST. The rule ships `:match/shadow? true` and `:rule/verdict :warn`:
   a match is counted (`shadow-hits`) and logged, and the predicate answers
   false so the turn ends unbothered. Flipping `:match/shadow? false` in the
   memory entry's ```guard-rule block is the switch; `:verdict :deny` is a
   LATER step, after a measurement window of its own (design section 8).

   SCOPE (design section 9b, which supersedes 4 and 9.1): `:rule/agent-kinds
   #{:coordinator}` and `:rule/projects nil` are hive-spi #46's shared keys,
   read by `candidate?` against the event's `:agent/kind` and `:project/ids`,
   which `hive-knowledge.guard.scope-enricher` resolves. A host that leaves
   them unresolved fires no scoped rule, which is the fail-closed direction.

   A DENY ON STOP FORCES CONTINUATION, and only on the Claude projection: its
   `->hook-output` encodes a Stop `:deny`/`:ask` as a top-level
   `{\"decision\" \"block\"}`. `hive-guard.hook-json/hook-output` (dirge, codex)
   still emits `hookSpecificOutput` for Stop, so this rule must not be armed
   there before that branch exists. That projection work is a separate
   deliverable and is NOT part of this namespace."
  (:require [clojure.string :as str]
            [hive-guard.coordinator-idle :as idle]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.question-at-stop :as q]
            [malli.core :as m]
            [taoensso.timbre :as log]))

;;; ===========================================================================
;;; PURE: the human-directed ask detector
;;; ---------------------------------------------------------------------------
;;;
;;; Narrower than `q/question-in`: that one fires on ANY question left to ANY
;;; reader (a parent, a reviewer, the operator), this one only on the shapes in
;;; which a lane is waiting on the HUMAN to type something. Four of the five
;;; readings are the ones Alice pasted from %3's turn end; the fifth is a bare
;;; question addressed to him by name.

(def type-here-re
  "An instruction to type the answer, in this window: `type \"merge #57-#60\"
   here`, \"type go here\". The window is what makes it human-directed; the
   action itself may be anything."
  #"(?i)\btype\s+[^\n]{0,60}?\s+here\b")

(def waiting-re
  "A declaration that the lane is waiting on a human. `waiting for your CI` is
   not this: the reply-word after `your` is required, so the possessive alone
   never fires."
  #"(?i)\b(?:waiting (?:on|for) (?:you|alice|pedro|buddhi)|awaiting your (?:answer|input|call|decision|go|word))\b")

(def your-call-re
  "A hand-off of the decision, in the offer shape: `your call:`, `your call?`,
   `your call.` at the end of the closing paragraph. `your call was right` is
   a report ABOUT a past call, not an offer, and does not match."
  #"(?i)\byour call\s*(?::|—|–|-|\?|\.?\s*$)")

(def human-name-re
  "A closing sentence that addresses the human by name and asks something:
   `Alice, merge #57-#60?`."
  #"(?i)^(?:pedro|buddhi|human|alice)\b[^?]*\?$")

(def decision-ask-re
  "A closing sentence that offers the human the decision: `Should I ...?`,
   `Do you want ...?`, `Which option ...?`, `Ok to ...?`."
  #"(?i)^(?:should i|do you want|would you|which option|ok to)\b[^?]*\?$")

(defn- sentences
  "Sentences of `text`, each keeping its closing punctuation. The same split as
   `hive-knowledge.guard.question-at-stop`'s private helper, restated because
   that one is private; kept here so this namespace's readings stay its own."
  [text]
  (->> (re-seq #"[^.!?\n]+[.!?]*" text)
       (map str/trim)
       (remove str/blank?)))

(defn- closing-paragraph
  "The last paragraph of `text`: everything after the last blank line."
  [text]
  (last (->> (str/split text #"\n\s*\n")
             (map str/trim)
             (remove str/blank?))))

(defn human-ask-in
  "The moment `text` leaves the HUMAN to answer, or nil. Read after
   `q/strip-quoted`, so fenced code, blockquotes and inline code — where a
   convention is quoted rather than obeyed — never match. In order:

     1. a `needs input:` line anywhere (line-anchored, so quoting the phrase
        mid-sentence in prose is not a directive);
     2. a `type ... here` instruction;
     3. a `waiting on you` / `awaiting your answer` declaration;
     4. `your call:` in the CLOSING paragraph (an offer, where it is made);
     5. a closing sentence addressed to the human by name, ending `?`;
     6. a closing sentence offering the human the decision, ending `?`.

   Returns the matched text, trimmed, so the decision can name exactly what it
   found. Pure, total."
  [text]
  (let [t       (q/strip-quoted text)
        closing (closing-paragraph t)]
    (or (some-> (re-find q/needs-input-re t) str/trim not-empty)
        (some-> (re-find type-here-re t) str/trim)
        (some-> (re-find waiting-re t) str/trim)
        (when closing
          (or (some-> (re-find your-call-re closing) str/trim)
              (some (fn [s] (when (re-find human-name-re s) s)) (sentences closing))
              (some (fn [s] (when (re-find decision-ask-re s) s)) (sentences closing)))))))

(m/=> human-ask-in [:=> [:cat :any] [:maybe :string]])

(defn human-ask-without-ask
  "The human-directed ask `turn` ended on when the turn raised no hive ask,
   else nil. `turn` is {:final-text s :tool-calls [{:name :input}] :prompt s}.
   nil when any call of the turn is an ask (`q/ask-call?`, so a turn that wrote
   \"needs input: (ask 7c1e4)\" AFTER sending the ask passes), or when the human
   prompt that opened the turn itself asked a question. Pure, total."
  [{:keys [final-text tool-calls prompt]}]
  (when-not (or (some q/ask-call? tool-calls) (q/prompt-asks? prompt))
    (human-ask-in final-text)))

(m/=> human-ask-without-ask [:=> [:cat [:maybe :map]] [:maybe :string]])

;;; ===========================================================================
;;; Predicate (shadow-aware)
;;; ---------------------------------------------------------------------------

(defonce ^:private shadow-hits*
  ;; rule-local counter of shadowed matches; reset by `reset-shadow-hits!`.
  (atom {:count 0 :last nil}))

(defn shadow-hits
  "{:count n :last {:question s :session s :agent s :at ms}}: the matches this
   rule would have shown while `:match/shadow?` is on. The rule-local companion
   of `hive-knowledge.guard.addon/status`' engine-wide `:shadowed`, which also
   counts what the durable ledger holds across restarts."
  []
  @shadow-hits*)

(defn reset-shadow-hits!
  "Zero the shadow counter. Returns nil."
  []
  (reset! shadow-hits* {:count 0 :last nil})
  nil)

(defn pred-idle-on-human
  "`:pred/idle-on-human`: the enricher found a human-directed ask with no ask
   raised (`:turn/idle-on-human`). PURE: reads that fact and the match spec,
   nothing else — not the transcript, not the registry, not the clock. Who the
   agent is was decided before evaluation (`:rule/agent-kinds`, and
   `coordinator-caller?` in the enricher).

   In shadow mode the match is counted and logged and the answer is false, so
   the turn ends unbothered."
  [event match-spec]
  (let [question (:turn/idle-on-human event)]
    (cond
      (not (and (string? question) (not (str/blank? question)))) false
      (q/shadow? match-spec)
      (do (swap! shadow-hits* (fn [{:keys [count]}]
                                {:count (inc count)
                                 :last  {:question question
                                         :session  (:session/id event)
                                         :agent    (:agent/id event)
                                         :at       (System/currentTimeMillis)}}))
          (log/info "guard [shadow]: idle-on-human WOULD warn"
                    {:session (:session/id event) :agent (:agent/id event)
                     :question question})
          false)
      :else true)))

(m/=> pred-idle-on-human [:=> [:cat :map :any] :boolean])

;;; ===========================================================================
;;; EFFECT: the enricher
;;; ---------------------------------------------------------------------------

(defn enricher
  "An enricher over `source`. At :stop, for an event `coordinator-caller?`
   calls a coordinator's, attaches `:turn/idle-on-human` when the ending turn
   asks the human without having raised an ask. A Stop that is already a
   re-entry after a block (`:stop/hook-active?`) is left alone, so a deny
   blocks once and never loops. Every other phase, and every ling's event,
   costs nothing. Total: a source that throws attaches nothing."
  [source]
  (fn [event]
    (if (or (not= :stop (:guard/phase event))
            (true? (:stop/hook-active? event))
            (not (idle/coordinator-caller? event)))
      event
      (try
        (if-let [question (human-ask-without-ask (q/ending-turn source event))]
          (assoc event :turn/idle-on-human question)
          event)
        (catch Throwable t
          (log/warn t "guard: idle-on-human could not read the turn; not judged")
          event)))))

;;; ===========================================================================
;;; The rule, as data
;;; ---------------------------------------------------------------------------

(def reason
  "Your turn is ending on a request for the human's input and no hive ask was raised. A bare \"needs input:\" line waits for a prompt that may never come and the lane goes idle. Ask him yourself: `mcp__hive__swarm command=\"hivemind ask\"` with question (one line), context (facts, the exact command, the trade-off), options, expects (confirm | choice | text). Then keep working on everything that does not depend on the answer (manage the running lings, plan the next wave), and leave the item on the merge list. Do not end the turn idle on a \"needs input:\" line.")

(def rule
  "The GuardRule this namespace serves, as it ships: shadow mode on, verdict
   :warn. `:rule/agent-kinds` and `:rule/projects` are hive-spi #46's shared
   scope keys (design 9b); `:rule/events` is dropped, `:rule/phases #{:stop}`
   already gates it in `candidate?`."
  {:rule/id          :guard/coordinator-idle-on-human
   :rule/phases      #{:stop}
   :rule/agent-kinds #{:coordinator}
   :rule/projects    nil
   :rule/match       {:match/pred :pred/idle-on-human
                      :match/shadow? true}
   :rule/verdict     :warn
   :rule/detail      :turn/idle-on-human
   :rule/citations   ["20261127182530-7a9a9276"]
   :rule/reason      reason})

(defn guard-rule-block
  "The fenced ```guard-rule block that makes `rule` live, for the memory entry
   that states the convention. The guard's memory
   source reads that block; editing it is what changes what fires — and
   `:match/shadow? false` is the switch out of shadow mode. Pure."
  []
  (str "```guard-rule\n"
       "{:rule/id          " (pr-str (:rule/id rule)) "\n"
       " :rule/phases      " (pr-str (:rule/phases rule)) "\n"
       " :rule/agent-kinds " (pr-str (:rule/agent-kinds rule)) "\n"
       " :rule/projects    " (pr-str (:rule/projects rule)) "\n"
       " :rule/match       " (pr-str (:rule/match rule)) "\n"
       " :rule/verdict     " (pr-str (:rule/verdict rule)) "\n"
       " :rule/detail      " (pr-str (:rule/detail rule)) "\n"
       " :rule/citations   " (pr-str (:rule/citations rule)) "\n"
       " :rule/reason      " (pr-str (:rule/reason rule)) "}\n"
       "```"))

;;; ===========================================================================
;;; Wiring
;;; ===========================================================================

(def pred-key :pred/idle-on-human)
(def enricher-key ::idle-on-human)

(defn install!
  "Register the predicate with the guard engine and the enricher with the guard
   addon, through `resolve-fn` (default `requiring-resolve`, so this namespace
   never requires the addon). `source` is the ending-turn port; the default is
   `q/default-source`: the turn the event carries (a bb-ling turn end over
   :mcp), else the Claude Code transcript tail. Returns {:pred? :enricher?}.
   Total."
  ([] (install! requiring-resolve (q/default-source)))
  ([resolve-fn source]
   (let [call (fn [sym & args]
                (try (when-let [f (resolve-fn sym)] (apply f args) true)
                     (catch Throwable _ false)))]
     {:pred?     (boolean (call 'hive-guard.core.match/register-pred!
                                pred-key #'pred-idle-on-human))
      :enricher? (boolean (call 'hive-knowledge.guard.addon/register-enricher!
                                enricher-key (enricher source)))})))

(defn uninstall!
  "Undo `install!`. Total."
  ([] (uninstall! requiring-resolve))
  ([resolve-fn]
   (doseq [[sym k] [['hive-guard.core.match/unregister-pred! pred-key]
                    ['hive-knowledge.guard.addon/unregister-enricher! enricher-key]]]
     (try (when-let [f (resolve-fn sym)] (f k)) (catch Throwable _ nil)))
   nil))

(defn register-preds!
  "Post-init hook entry (`:guard-idle-on-human-preds`): `install!` against the
   live engine and addon. The rule itself reaches memory through its
   ```guard-rule block; registering the predicate first is what keeps a block
   naming `:pred/idle-on-human` from being dropped at refresh."
  []
  (install!))
