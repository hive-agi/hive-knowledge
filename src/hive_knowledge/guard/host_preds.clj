;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.host-preds
  "Guard predicates that judge WHO acts or WHAT a hive session writes. They
   are host knowledge, so they live here and plug into the open-core engine
   (`hive-guard.core.match`) through its `register-pred!` seam:

     :pred/argv-by-agent          the command invokes `:match/argv` AND the
                                  caller is a judged agent
                                  (`agent-judge/judged-agent?`).
     :pred/ai-attribution         a commit, tag or PR/issue message the event
                                  carries holds an AI attribution, by the
                                  grammar (`attribution-scope`).
     :pred/ai-attribution-pattern the same message texts match the rule's
                                  `:match/message-pattern` regex, else the
                                  axiom's (`attribution-scope/axiom-pattern`).

   Neither attribution predicate judges any other text, a file a heredoc
   writes included. All are total. `register-preds!` runs from a post-init
   hook ahead of the guard addon, and again when the namespace loads, so a
   rule naming any of them is admitted at the first refresh."
  (:require [hive-guard.core.match :as gm]
            [hive-knowledge.guard.agent-judge :as agent-judge]
            [hive-knowledge.guard.attribution-scope :as attribution-scope]
            [taoensso.timbre :as log]
            [malli.core :as m]
            [hive-knowledge.guard.identity-scope :as identity-scope]
            [hive-knowledge.guard.script-exec :as script-exec]))

(defn pred-argv-by-agent
  "True when the event's command invokes `:match/argv` AND
   `agent-judge/judged-agent?` holds for it.

   Only hivemind pushes, and only after review: a ling commits locally and
   reports, the coordinator reads the diff and pushes. The argv alone cannot
   say that, because the same `git push` is right from the coordinator and
   wrong from a ling; WHO runs it is the fact that separates them.

   No `:match/argv` matches nothing, so a rule cannot refuse every command an
   agent runs by omission. Pure and total; no shell is consulted."
  [event match-spec]
  (let [argv (seq (:match/argv match-spec))]
    (boolean (and argv
                  (agent-judge/judged-agent? event match-spec)
                  (gm/argv-match? (gm/command-of event) (vec argv))))))

(m/=> pred-argv-by-agent [:=> [:cat [:map {:closed false}] [:map {:closed false}]] :boolean])

;; The registry holds VARS, so a hot reload of this namespace (or of one a pred
;; is built from) reaches the guard without a second `register-preds!`. The
;; factory-built preds are therefore named fns that build their closure per call
;; (cheap: a closure over a port).

(defn pred-ai-attribution
  "`:pred/ai-attribution` over the real filesystem port."
  [event match-spec]
  ((attribution-scope/make-pred attribution-scope/default-ports) event match-spec))

(defn pred-ai-attribution-pattern
  "`:pred/ai-attribution-pattern` over the real filesystem port."
  [event match-spec]
  ((attribution-scope/make-pattern-pred attribution-scope/default-ports) event match-spec))

(defn pred-argv-match-scripts
  "`:pred/argv-match-scripts` over the real filesystem port."
  [event match-spec]
  ((script-exec/make-argv-scripts-pred script-exec/default-ports) event match-spec))

(defn pred-git-identity-pattern
  "`:pred/git-identity-pattern`."
  [event match-spec]
  ((identity-scope/make-pred) event match-spec))

(m/=> pred-ai-attribution [:=> [:cat :map :map] :boolean])
(m/=> pred-ai-attribution-pattern [:=> [:cat :map :map] :boolean])
(m/=> pred-argv-match-scripts [:=> [:cat :map :map] :boolean])
(m/=> pred-git-identity-pattern [:=> [:cat :map :map] :boolean])

(def predicates
  "pred-key -> pred VAR. The whole contribution, as data. Both attribution
   predicates read only commit, tag and PR or issue message text, through the
   real filesystem port (`attribution-scope/default-ports`):
   `:pred/ai-attribution` judges it with the grammar,
   `:pred/ai-attribution-pattern` with the rule's `:match/message-pattern`
   (the axiom's regex when the rule names none).
   `:pred/argv-match-scripts` is `:pred/argv-match` that also judges the text
   of a local script file the command executes (`script-exec`)."
  {:pred/argv-by-agent          #'pred-argv-by-agent
   :pred/ai-attribution         #'pred-ai-attribution
   :pred/ai-attribution-pattern #'pred-ai-attribution-pattern
   :pred/argv-match-scripts     #'pred-argv-match-scripts
   :pred/git-identity-pattern   #'pred-git-identity-pattern})

(def enricher-key
  "Key of the enricher that explains an attribution refusal."
  ::ai-attribution-detail)

(defn register-enricher!
  "Register the attribution enricher with the guard addon, so a refusal by
   `attribution-scope/rule-id` quotes the matched span and names the commit or
   body it judged. The addon is resolved, not required: it is the host of this
   seam, and loading this namespace must not depend on it. Returns the key, or
   nil when the addon cannot be resolved."
  []
  (if-let [register (try
                      (requiring-resolve 'hive-knowledge.guard.addon/register-enricher!)
                      (catch Exception e
                        (log/warn e "guard: addon unresolvable; attribution refusals carry no detail")
                        nil))]
    (register enricher-key (attribution-scope/make-enricher attribution-scope/default-ports))
    nil))

(m/=> register-enricher! [:=> [:cat] :any])

(defn register-preds!
  "Register `predicates` with the engine, and the attribution enricher with the
   guard addon. Idempotent. Returns the predicate keys."
  []
  (register-enricher!)
  (mapv (fn [[k f]] (gm/register-pred! k f) k) predicates))

(m/=> register-preds! [:=> [:cat] [:vector :keyword]])

(register-preds!)
