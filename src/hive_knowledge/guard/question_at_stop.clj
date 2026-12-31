;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.question-at-stop
  "`:guard/question-at-stop-use-ask`: a turn that ENDS on a question for the
   user (or the parent) without raising a hive ask is reminded to raise one.
   The operator, 2026-11-22: \"when agents get to a point where they have a question
   for user, and stop the loop, they should be reminded to use hive-ask,
   instead of waiting a new prompt\". an earlier bug report.

   Three strata, the shape of `hive-guard.coordinator-idle`:

     PURE    `strip-quoted`, `question-in`, `ask-call?`, `prompt-asks?`,
             `question-without-ask`, `pred-question-without-ask`: read only
             their arguments. The pred reads `:turn/question`, a fact the
             enricher attached.
     PORT    `ITurnSource`: the turn that is ending, as plain data
             {:final-text s :tool-calls [{:name s :input m}] :prompt s}.
             `static-turn-source` for tests; `event-turn-source` for a harness
             that hands the turn in the event (the bb-ling turn end over
             :mcp); `claude-transcript-source` reads a Claude Code session's
             JSONL transcript tail.
     EFFECT  `enrich`: at :stop only, asks the source and attaches
             `:turn/question` (the question it found) when the turn asked
             without an ask. Every other phase costs nothing. Total.

   NOT FIRED when the turn already raised an ask (hivemind ask, AskUserQuestion,
   ss ask), when the human prompt of the turn itself asked a question (an
   answer is not an ask), when the text's only question sits inside fenced
   code, inline code or a blockquote, or on a Stop that is already a re-entry
   after a block (`:stop/hook-active?`, so an escalation to :deny blocks once).

   SHADOW FIRST. The rule block carries `:match/shadow? true` until the
   measurement says it is quiet enough: a shadowed match is counted
   (`shadow-hits`) and logged, and the predicate answers false so nothing is
   shown. Setting `:match/shadow? false` in the memory entry's rule block is
   the switch to the rule's own verdict (:warn).

   DEPLOY ORDER. The predicate must be registered (post-init hook
   `:guard-question-at-stop-preds`) in the live JVM before the guard-rule block
   reaches memory; a block naming an unregistered predicate is dropped at
   refresh."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.pred.session-tools :as session-tools]
            [malli.core :as m]
            [taoensso.timbre :as log]))

;;; ===========================================================================
;;; PURE: the question detector
;;; ---------------------------------------------------------------------------

(def ^:private fence-re
  "A fenced code block, ``` or ~~~, closed or running to the end."
  #"(?ms)^[ \t]*(```|~~~).*?(?:^[ \t]*\1[ \t]*$|\z)")

(def ^:private inline-code-re #"`[^`\n]*`")

(defn strip-quoted
  "`text` without the parts that are not the agent speaking: fenced code
   blocks, blockquote lines (`>`) and inline code spans. Pure, total."
  [text]
  (if-not (string? text)
    ""
    (->> (str/split-lines (str/replace text fence-re ""))
         (remove #(re-find #"^\s*>" %))
         (str/join "\n")
         (#(str/replace % inline-code-re "")))))

(m/=> strip-quoted [:=> [:cat :any] :string])

(defn- paragraphs [text]
  (->> (str/split text #"\n\s*\n")
       (map str/trim)
       (remove str/blank?)))

(defn- sentences
  "Sentences of `para`, each keeping its closing punctuation."
  [para]
  (->> (re-seq #"[^.!?\n]+[.!?]*" para)
       (map str/trim)
       (remove str/blank?)))

(def needs-input-re
  "A `needs input:` line, optionally bulleted or bold."
  #"(?im)^\s*(?:[-*]\s*)?\**\s*needs[ -]input\s*\**\s*:.*$")

(def addressed-re
  "A sentence that asks the reader to decide or answer."
  #"(?i)^(?:[\w-]+,\s*)?(?:should i|shall i|shall we|should we|do you want|would you like|would you prefer|do you prefer|which (?:option|one|of)|want me to|ok to|okay to|can i|may i|is it ok|is that ok|any objection|proceed\b|go ahead\b)")

(def closing-request-re
  "A closing line that waits on the reader without a question mark."
  #"(?i)\b(?:let me know|please confirm|your call|awaiting your|waiting for your|tell me (?:which|whether|if)|confirm (?:whether|if|which))\b")

(defn question-in
  "The question `text` leaves for its reader, or nil. After `strip-quoted`:
   a `needs input:` line anywhere; an addressed question (\"Should I\",
   \"Do you want\", \"Which option\", ...) ending in `?` anywhere; and in the
   closing paragraph, a last sentence ending in `?` or a waiting request
   (\"let me know\", \"please confirm\"). Pure, total."
  [text]
  (let [t       (strip-quoted text)
        paras   (paragraphs t)
        closing (last paras)]
    (or (some-> (re-find needs-input-re t) str/trim)
        (some (fn [s] (when (and (str/ends-with? s "?") (re-find addressed-re s)) s))
              (mapcat sentences paras))
        (when closing
          (let [last-s (last (sentences closing))]
            (or (when (and last-s (str/ends-with? last-s "?")) last-s)
                (some (fn [s] (when (re-find closing-request-re s) s))
                      (sentences closing))))))))

(m/=> question-in [:=> [:cat :any] [:maybe :string]])

(defn prompt-asks?
  "True when the human prompt that opened the turn itself asks a question,
   so the turn's text is an ANSWER, not an ask. Pure, total."
  [prompt]
  (boolean (some #(str/ends-with? % "?")
                 (mapcat sentences (paragraphs (strip-quoted prompt))))))

(m/=> prompt-asks? [:=> [:cat :any] :boolean])

;;; ===========================================================================
;;; PURE: was an ask raised this turn?
;;; ---------------------------------------------------------------------------

(def ^:private ask-commands
  "Swarm commands that raise an ask: `hivemind ask`, a bare `ask`, and the
   sixth-sense `ss ask`."
  #"(?i)^\s*(?:hivemind\s+ask|ss\s+ask|ask)\b")

(defn- input-get [in k]
  (when (map? in) (or (get in k) (get in (name k)))))

(defn ask-call?
  "True when tool call `{:name s :input m}` raises an ask for a human or a
   parent: Claude Code's AskUserQuestion, a swarm\\/multi call whose command
   is `hivemind ask` \\/ `ask` \\/ `ss ask`, or a hivemind_ask-style tool.
   Pure, total."
  [{:keys [name input]}]
  (let [input (if (and (map? input) (string? (:raw input)))
                ;; a headless loop hands the wire's JSON arguments unparsed
                (or (try (json/parse-string (:raw input) true) (catch Exception _ nil)) input)
                input)
        n   (gm/normalize-tool-name (str name))
        cmd (str (input-get input :command))]
    (boolean
     (or (= "askuserquestion" n)
         (re-find #"(?:^|_)(?:hivemind_ask|ask_user)$" (str/lower-case (str name)))
         (and (re-find #"(?:^|__)(?:swarm|multi)$" (str/lower-case (str name)))
              (or (re-find ask-commands cmd)
                  (and (= "hivemind" (str (input-get input :tool)))
                       (re-find #"(?i)^\s*ask\b" cmd))))))))

(m/=> ask-call? [:=> [:cat :any] :boolean])

(defn question-without-ask
  "The question `turn` ended on when it raised no ask, else nil. `turn` is
   {:final-text s :tool-calls [{:name :input}] :prompt s}. nil when any call
   of the turn is an ask, or the turn's prompt asked a question. Pure."
  [{:keys [final-text tool-calls prompt]}]
  (when-not (or (some ask-call? tool-calls) (prompt-asks? prompt))
    (question-in final-text)))

(m/=> question-without-ask [:=> [:cat [:maybe :map]] [:maybe :string]])

;;; ===========================================================================
;;; Predicate (shadow-aware)
;;; ---------------------------------------------------------------------------

(defonce ^:private shadow-hits*
  ;; rule-less counter of shadowed matches; reset by `reset-shadow-hits!`.
  (atom {:count 0 :last nil}))

(defn shadow-hits
  "{:count n :last {:question s :session s :at ms}}: the matches the rule
   would have shown while `:match/shadow?` is on."
  []
  @shadow-hits*)

(defn reset-shadow-hits!
  "Zero the shadow counter. Returns nil."
  []
  (reset! shadow-hits* {:count 0 :last nil})
  nil)

(defn shadow?
  "True unless the match spec sets `:match/shadow?` to false: a rule block
   that does not say is in shadow mode. Pure."
  [match-spec]
  (not (false? (:match/shadow? match-spec))))

(defn pred-question-without-ask
  "`:pred/question-without-ask`: the enricher found a question with no ask
   (`:turn/question`). In shadow mode the match is counted and logged, and
   the answer is false, so the turn ends unbothered."
  [event match-spec]
  (let [q (:turn/question event)]
    (cond
      (not (and (string? q) (not (str/blank? q)))) false
      (shadow? match-spec)
      (do (swap! shadow-hits* (fn [{:keys [count]}]
                                {:count (inc count)
                                 :last  {:question q :session (:session/id event)
                                         :agent (:agent/id event)
                                         :at (System/currentTimeMillis)}}))
          (log/info "guard [shadow]: question-at-stop WOULD warn"
                    {:session (:session/id event) :agent (:agent/id event) :question q})
          false)
      :else true)))

(m/=> pred-question-without-ask [:=> [:cat :map :any] :boolean])

;;; ===========================================================================
;;; PORT: the turn that is ending
;;; ---------------------------------------------------------------------------

(defprotocol ITurnSource
  "Where the ending turn is read from."
  (ending-turn [this event]
    "{:final-text s :tool-calls [{:name s :input m}] :prompt s} for the turn
     `event` (a :stop GuardEvent) ends, or nil when this source cannot see it.
     May throw: the enricher contains it."))

(defn static-turn-source
  "An ITurnSource answering `turn` for every event. For tests."
  [turn]
  (reify ITurnSource (ending-turn [_ _] turn)))

(defn event-turn
  "The turn a harness handed in the event itself (`:turn/final-text`,
   `:turn/tool-calls`, `:turn/prompt`), or nil when it handed none. The
   bb-ling turn end reaches the guard this way over :mcp. Pure."
  [event]
  (when (contains? event :turn/final-text)
    {:final-text (:turn/final-text event)
     :tool-calls (vec (:turn/tool-calls event))
     :prompt     (:turn/prompt event)}))

(defn event-turn-source
  "The ITurnSource over `event-turn`."
  []
  (reify ITurnSource (ending-turn [_ event] (event-turn event))))

;;; --- Claude Code transcript (JSONL) -----------------------------------------

(defn- parse-line [line]
  (try (json/parse-string line true) (catch Exception _ nil)))

(defn- blocks [entry]
  (let [c (get-in entry [:message :content])]
    (cond (string? c)     [{:type "text" :text c}]
          (sequential? c) c
          :else           [])))

(defn- prompt-entry?
  "A user entry a human typed: text, not a tool result, not a harness notice."
  [entry]
  (and (= "user" (:type entry))
       (not (:isMeta entry))
       (let [bs (blocks entry)]
         (and (seq bs)
              (not-any? #(= "tool_result" (:type %)) bs)
              (some #(and (= "text" (:type %)) (not (str/blank? (:text %)))) bs)))))

(defn transcript-turn
  "The last turn of a Claude Code transcript `text` (JSONL): the human prompt
   that opened it, every tool call after it, and the assistant's last text.
   nil when the text holds no assistant reply. Pure, total."
  [text]
  (when (string? text)
    (let [entries (keep parse-line (str/split-lines text))
          turn    (reverse (take-while (complement prompt-entry?) (reverse entries)))
          prompt  (last (filter prompt-entry? entries))
          asst    (filter #(= "assistant" (:type %)) turn)
          calls   (for [e asst b (blocks e) :when (= "tool_use" (:type b))]
                    {:name (:name b) :input (:input b)})
          texts   (for [e asst b (blocks e)
                        :when (and (= "text" (:type b)) (not (str/blank? (:text b))))]
                    (:text b))]
      (when (seq texts)
        {:final-text (last texts)
         :tool-calls (vec calls)
         :prompt     (when prompt
                       (str/join "\n" (keep #(when (= "text" (:type %)) (:text %))
                                            (blocks prompt))))}))))

(m/=> transcript-turn [:=> [:cat :any] [:maybe :map]])

(defn claude-transcript-source
  "The ITurnSource over a Claude Code session transcript: the event's
   `:transcript/path` (the Stop hook's transcript_path), else the session's
   file found by `session-tools/locate-transcript`. `read-fn` is the read
   seam, (fn [path n-bytes] -> text|nil), default `session-tools/read-tail`."
  ([] (claude-transcript-source session-tools/read-tail))
  ([read-fn]
   (reify ITurnSource
     (ending-turn [_ event]
       (when-let [p (or (:transcript/path event)
                        (session-tools/locate-transcript (:session/id event)))]
         (transcript-turn (read-fn p session-tools/tail-bytes)))))))

(defn first-source
  "An ITurnSource asking `sources` in order; the first non-nil turn wins."
  [& sources]
  (reify ITurnSource
    (ending-turn [_ event] (some #(ending-turn % event) sources))))

(defn default-source
  "The live source: the turn the event carries, else the Claude transcript."
  []
  (first-source (event-turn-source) (claude-transcript-source)))

;;; ===========================================================================
;;; EFFECT: the enricher
;;; ---------------------------------------------------------------------------

(defn enricher
  "An enricher over `source`. At :stop, attaches `:turn/question` when the
   ending turn asked without an ask. A Stop that is already a re-entry after
   a block (`:stop/hook-active?`) is left alone, so the rule can never hold a
   turn twice. Every other phase is returned untouched. Total."
  [source]
  (fn [event]
    (if (or (not= :stop (:guard/phase event)) (true? (:stop/hook-active? event)))
      event
      (try
        (if-let [q (question-without-ask (ending-turn source event))]
          (assoc event :turn/question q)
          event)
        (catch Throwable t
          (log/warn t "guard: question-at-stop could not read the turn; not judged")
          event)))))

;;; ===========================================================================
;;; The rule, as data
;;; ---------------------------------------------------------------------------

(def reason
  "Your turn is ending on a question for the user (or your parent), and no hive ask was raised. A bare question in the final text waits for a prompt that may never come, and the loop stops. Raise it instead: `mcp__hive__swarm command=\"hivemind ask\"` with question (one line), options (when there are choices), context (what was found, what was tried, the trade-off) and expects (confirm | choice | text); a ling asks its parent the same way, or with `ss ask`. Then keep working on what does not depend on the answer, or park on the ask (`swarm await create` + `park`). Do not end the loop waiting for a new prompt.")

(def rule
  "The GuardRule this namespace serves, as it ships: shadow mode on."
  {:rule/id      :guard/question-at-stop-use-ask
   :rule/phases  #{:stop}
   :rule/match   {:match/pred :pred/question-without-ask
                  :match/shadow? true}
   :rule/verdict :warn
   :rule/detail  :turn/question
   :rule/reason  reason})

(defn guard-rule-block
  "The fenced ```guard-rule block that makes `rule` live, for the memory
   entry that states it. Pure."
  []
  (str "```guard-rule\n"
       "{:rule/id      " (pr-str (:rule/id rule)) "\n"
       " :rule/phases  " (pr-str (:rule/phases rule)) "\n"
       " :rule/match   " (pr-str (:rule/match rule)) "\n"
       " :rule/verdict " (pr-str (:rule/verdict rule)) "\n"
       " :rule/detail  " (pr-str (:rule/detail rule)) "\n"
       " :rule/reason  " (pr-str (:rule/reason rule)) "}\n"
       "```"))

;;; ===========================================================================
;;; Wiring
;;; ---------------------------------------------------------------------------

(def pred-key :pred/question-without-ask)
(def enricher-key ::question-at-stop)

(defn install!
  "Register the predicate with the guard engine and the enricher with the
   guard addon, through `resolve-fn` (default `requiring-resolve`, so this
   namespace never requires the addon). Returns {:pred? :enricher?}. Total."
  ([] (install! requiring-resolve (default-source)))
  ([resolve-fn source]
   (let [call (fn [sym & args]
                (try (when-let [f (resolve-fn sym)] (apply f args) true)
                     (catch Throwable _ false)))]
     {:pred?     (boolean (call 'hive-guard.core.match/register-pred!
                                pred-key #'pred-question-without-ask))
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
  "Post-init hook entry: `install!` against the live engine and addon."
  []
  (install!))
