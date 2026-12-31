;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.ask
  "What an `:ask` verdict becomes at the seam.

     native asker  — the harness prompts the operator itself (Claude Code's
                     permissionDecision \"ask\"). The :ask is returned as is and
                     the call is remembered for `default-grant-ttl-ms`.
     remembered    — the same call reaching another harness (the MCP floor)
                     within that window runs: it got there because the
                     operator said yes. Single use.
     anything else — the operator is asked through an IConsent channel
                     (hive.cloak, through hive-knowledge.host.cloak). An explicit yes is an
                     :allow; anything short of it is a :deny carrying the
                     rule's reason and why the grant failed."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [hive-dsl.result :as r]
            [hive-guard.core.ledger :as ledger]
            [hive-knowledge.host.cloak :as consent]
            [hive-knowledge.guard.consent :as evidence]
            [hive-knowledge.guard.consent-ledger :as cledger]
            [hive-spi.guard.decision :as gd]
            [malli.core :as m]
            [hive-knowledge.guard.permission :as permission]
            [hive-knowledge.guard.request-route :as route]
            [hive-knowledge.host.swarm :as swarm]
            [taoensso.timbre :as log]))

(def default-native-askers
  "Harnesses whose own prompt answers an :ask: Claude Code's
   `permissionDecision \"ask\"` and Antigravity's `decision \"force_ask\"`."
  #{:claude-code :antigravity})

(def default-grant-ttl-ms
  "How long a call a native asker prompted for stays grantable elsewhere."
  600000)

(def ^:private preview-chars 240)

(defn tool-key
  "`tool-name` without an `mcp__<server>__` prefix, so a harness's name for an
   MCP tool and the server's own name agree. Pure."
  [tool-name]
  (some-> tool-name str (str/replace #"^mcp__.+?__" "")))

(m/=> tool-key [:=> [:cat :any] [:maybe :string]])

(defn- key-text [k]
  (if (keyword? k) (subs (str k) 1) (str k)))

(defn- canonical
  "`x` with every map sorted and keyed by text."
  [x]
  (walk/postwalk
   (fn [v]
     (if (map? v)
       (into (sorted-map) (map (fn [[k v']] [(key-text k) v'])) v)
       v))
   x))

(def transport-keys
  "Top-level input keys a transport stamps onto a call without the caller
   naming them. The MCP floor adds `agent_id`; Claude Code's hook never sees it."
  #{"agent_id"})

(defn fingerprint
  "Digest of the call `event` describes: its session id, its `tool-key` and
   its input, with transport-stamped top-level keys dropped: every
   `_`-prefixed key and the keys in `transport-keys`. The session is part of
   the key, so a prompt recorded for one session is never another session's
   yes (review 20261204185354-1ce6b7a8, step 3). Pure."
  [event]
  (let [input (->> (canonical (or (:tool/input event) {}))
                   (remove (fn [[k _]] (or (str/starts-with? k "_")
                                           (contains? transport-keys k))))
                   (into (sorted-map)))]
    (ledger/digest12 [(:session/id event) (tool-key (:tool/name event)) input])))

(m/=> fingerprint [:=> [:cat [:map {:closed false}]] :string])

(defonce ^:private asked*
  ;; fingerprint -> expiry epoch-ms
  (atom {}))

(defn remember-ask!
  "Record that the operator was prompted for the call `fp`, grantable until
   `now` + `ttl-ms`. `grant`, when given, is the session grant
   {:session sid :projects #{id ...}} that call's yes earns (see
   `take-ask!`). Expired records are dropped. Returns fp."
  ([fp now ttl-ms] (remember-ask! fp now ttl-ms nil))
  ([fp now ttl-ms grant]
   (swap! asked* (fn [m]
                   (-> (into {} (filter (fn [[_ {:keys [exp]}]] (> (long exp) (long now)))) m)
                       (assoc fp {:exp (+ (long now) (long ttl-ms)) :grant grant}))))
   fp))

(defn take-ask!
  "The record {:exp :grant} of the call `fp`, exactly once, when it was
   prompted for and has not expired at `now`; else nil. The record is
   removed either way."
  [fp now]
  (let [[old _] (swap-vals! asked* dissoc fp)
        rec     (get old fp)]
    (when (some-> rec :exp long (> (long now)))
      rec)))

(defn consume-ask!
  "True, exactly once, when the call `fp` was prompted for and has not expired
   at `now`. The record is removed either way."
  [fp now]
  (boolean (take-ask! fp now)))

(def default-pending-ttl-ms
  "How long a native asker's prompt waits for the PostToolUse that proves the
   operator's yes. A prompt left unanswered longer grants nothing."
  900000)

(defonce ^:private pending*
  ;; {[session-id tool-use-id] {:exp epoch-ms :tool tool-key :grant grant}}:
  ;; native-asker prompts whose answer is not known yet. In memory only, like
  ;; the permissions it turns into.
  (atom {}))

(defonce ^:private announced*
  ;; {[session-or-agent call-id] expiry epoch-ms}: native prompts already
  ;; announced as an ask sense, so a re-entered hook for the same call
  ;; announces nothing (see `ask-identity`).
  (atom {}))

(defn- live [m now]
  (into {} (filter (fn [[_ {:keys [exp]}]] (> (long exp) (long now)))) m))

(defn remember-pending!
  "Record that a native asker prompted for the call `use-id` of `grant`'s
   session, whose yes earns `grant` ({:session sid :projects #{id ...}}).
   `tool` is the call's `tool-key`. Expired records are dropped. A blank
   session or tool-use id, or a grant naming no project, records nothing.
   Returns nil."
  [use-id tool grant now ttl-ms]
  (let [sid (:session grant)]
    (when (and (string? sid) (not (str/blank? sid))
               (string? use-id) (not (str/blank? use-id))
               (seq (:projects grant)))
      (swap! pending* (fn [m]
                        (assoc (live m now) [sid use-id]
                               {:exp (+ (long now) (long ttl-ms)) :tool tool :grant grant}))))
    nil))

(m/=> remember-pending! [:=> [:cat [:maybe :string] [:maybe :string] [:maybe :map] :int :int] :nil])

(defn pending-asks
  "Every pending prompt record, keyed by [session-id tool-use-id]."
  []
  @pending*)

(m/=> pending-asks [:=> [:cat] [:map-of [:tuple :string :string]
                                 [:map [:exp :int] [:tool [:maybe :string]] [:grant :map]]]])

(defonce ^:private project-grants*
  ;; [session-id project-id] -> operator-granted session or timed permission.
  ;; Restarting the JVM forgets permissions rather than widening them.
  (atom {}))

(defn permissions
  "Active project permissions. Explicit now keeps expiry checks testable."
  ([] (permissions (System/currentTimeMillis)))
  ([now] (->> @project-grants* vals (filter #(permission/active? % now))
              (sort-by (juxt :session :project)) vec)))

(m/=> permissions [:function
                   [:=> [:cat] [:vector permission/Permission]]
                   [:=> [:cat :int] [:vector permission/Permission]]])

(defn revoke-permission!
  "Remove one session/project permission, and the pending handoffs and native
   prompts that would grant it again."
  [session project]
  (let [for-it? (fn [[_ {:keys [grant]}]]
                  (and (= session (:session grant))
                       (contains? (:projects grant) project)))]
    (swap! project-grants* dissoc [session project])
    (swap! asked* (fn [m] (into {} (remove for-it?) m)))
    (swap! pending* (fn [m] (into {} (remove for-it?) m))))
  nil)

(m/=> revoke-permission! [:=> [:cat :string :string] :nil])

(defn request-permission!
  "Ask the operator for a project permission. A request or an unsuccessful
   consent answer installs nothing. clock is read after consent, so a timed
   grant starts when approved. Only a yes with `consent/Evidence` grants; a
   consent port's `{:ok :granted}` grants only with its `:approved-via`
   (guard.consent/port-answer), and the permission stores that backend.
   `record` (row -> any), when given, is told of the ask, granted or refused
   (guard.consent-ledger)."
  [params {:keys [consent clock record surface-of] :or {clock #(System/currentTimeMillis)}}]
  (try
    (r/let-ok [req (permission/agent-request params)]
      (let [answer (cledger/ask! record consent (permission/consent-request req)
                                 (assoc (select-keys req [:session :project :minutes :reason])
                                        :kind :permission :asked-by-source :claimed)
                                 surface-of)]
        (if (and (r/ok? answer) (evidence/approved-via (:ok answer)))
          (let [g (permission/grant req (clock) (:ok answer))]
            (revoke-permission! (:session g) (:project g))
            (swap! project-grants* assoc [(:session g) (:project g)] g)
            (r/ok g))
          (r/err :guard/permission-refused
                 {:reason  (:reason answer)
                  :message (str "the operator did not grant the permission: "
                                (or (:message answer) "no answer"))}))))
    (catch Throwable e
      (r/err :guard/permission-refused
             {:reason  :channel-failed
              :message (str "the consent channel failed: " (ex-message e))}))))

(m/=> request-permission! [:=> [:cat :map [:map [:consent {:optional true} :any]
                                           [:clock {:optional true} ifn?]
                                           [:record {:optional true} [:maybe ifn?]]
                                           [:surface-of {:optional true} [:maybe ifn?]]]]
                          permission/PermissionResult])

(defn grant-session!
  "Record the operator's yes, proven by `evidence` (guard.consent/Evidence),
   for every project in the named session. No valid evidence, a blank session
   or an empty project set grants nothing (review 20261204185354-1ce6b7a8,
   step 2)."
  ([grant now] (grant-session! grant now nil))
  ([{:keys [session projects]} now evidence]
   (when (and (string? session) (not (str/blank? session)) (seq projects)
              (evidence/valid-evidence? evidence))
     (swap! project-grants* into
            (map (fn [p] [[session p]
                          (permission/grant {:session session :project p :duration :session}
                                            now evidence)]))
            projects))
   nil))

(defn observe-post-tool!
  "A native asker ran the call `event` describes (`:guard/phase :post-tool`).
   The pending prompt for the same [session tool-use-id] is SPENT and nothing
   is granted: that the call ran is no evidence that a person said yes
   (Claude Code's auto and bypass modes run prompted calls unasked), so it
   never becomes a project permission (review 20261204185354-1ce6b7a8,
   step 1). Returns nil. Never throws."
  [event now native-askers]
  (try
    (let [sid (:session/id event)
          uid (:tool/use-id event)]
      (when (and (= :post-tool (:guard/phase event))
                 (contains? native-askers (:guard/harness event))
                 (string? sid) (string? uid))
        (swap! pending* dissoc [sid uid])
        nil))
    (catch Exception _unobserved nil)))

(m/=> observe-post-tool! [:=> [:cat [:map {:closed false}] :int [:set :keyword]] [:maybe :map]])

(defn session-granted?
  "True when every project is permitted for the named session at now."
  ([grant] (session-granted? grant (System/currentTimeMillis)))
  ([{:keys [session projects]} now]
   (let [g @project-grants*]
     (boolean (and (string? session) (seq projects)
                   (every? #(permission/active? (get g [session %]) now) projects))))))

(m/=> session-granted? [:function
                       [:=> [:cat [:map {:closed false}]] :boolean]
                       [:=> [:cat [:map {:closed false}] :int] :boolean]])

(defn session-grants
  "Every active [session-id project-id] permission."
  []
  (into #{} (map (juxt :session :project)) (permissions)))

(m/=> session-grants [:=> [:cat] [:set [:tuple :string :any]]])

(defn clear-asks!
  "Forget every remembered prompt, every pending prompt and every project
   permission."
  []
  (reset! asked* {})
  (reset! pending* {})
  (reset! announced* {})
  (reset! project-grants* {}))

(defn- preview [x]
  (let [s (pr-str x)]
    (if (> (count s) preview-chars) (str (subs s 0 (- preview-chars 3)) "...") s)))

(defn consent-request
  "The `:guard-ask` consent request for `decision` judged on `event`. Pure."
  [decision event]
  {:kind    :guard-ask
   :tool    (or (some-> (:tool/name event) str not-empty)
                (some-> (:guard/phase event) name)
                "this moment")
   :call    (preview (or (:tool/input event) {}))
   :rule-id (or (some-> (:guard/rule-id decision) key-text) "unnamed rule")
   :reason  (:guard/reason decision)})

(m/=> consent-request [:=> [:cat [:map {:closed false}] [:map {:closed false}]] [:map {:closed false} [:kind [:= :guard-ask]] [:tool :string] [:call :string] [:rule-id :string]]])

(defonce ^:private yes-hooks*
  ;; rule-id -> (fn [event sessions now]): told of the operator's yes to that
  ;; rule's ask, so the rule can remember what the yes approved (see
  ;; `register-yes-hook!`). Called only from `resolve-ask`, after a yes.
  (atom {}))

(defn register-yes-hook!
  "Register `f`, (fn [event sessions now]), to be told each time the operator
   says yes to an ask of `rule-id`: through the consent channel, or a native
   prompt whose prompted call reached the floor. `sessions` are the session
   ids of the prompted call (the native harness's, when it prompted). Only
   `resolve-ask` calls it, and only after a yes, so a rule may record an
   approval there and nowhere else. Returns rule-id."
  [rule-id f]
  (swap! yes-hooks* assoc rule-id f)
  rule-id)

(m/=> register-yes-hook! [:=> [:cat :keyword [:=> [:cat :map [:vector :string] :int] :any]] :keyword])

(defn unregister-yes-hook!
  "Remove the yes hook of `rule-id`. Returns rule-id."
  [rule-id]
  (swap! yes-hooks* dissoc rule-id)
  rule-id)

(m/=> unregister-yes-hook! [:=> [:cat :keyword] :keyword])

(defn- told-yes!
  "Tell `decision`'s rule its ask was answered yes. Total: a hook that throws
   changes nothing about the grant already made."
  [decision event sessions now]
  (when-let [f (get @yes-hooks* (:guard/rule-id decision))]
    (try (f event (vec (remove nil? sessions)) now)
         (catch Throwable _hook-failed nil))))

(defn- yes-sessions
  "What a native prompt's remembered record carries for a rule with a yes
   hook: the prompted call's session, so the yes that later reaches the floor
   approves for the session that was actually prompted."
  [decision event grant]
  (if (and (contains? @yes-hooks* (:guard/rule-id decision))
           (string? (:session/id event)))
    (assoc (or grant {}) :yes-sessions [(:session/id event)])
    grant))

(defn- granted [decision how]
  (assoc decision
         :guard/verdict :allow
         :guard/granted how
         :guard/would-verdict :ask))

(defn- refused [decision why]
  (assoc decision
         :guard/verdict :deny
         :guard/would-verdict :ask
         :guard/reason (str (:guard/reason decision)
                            "\n\nThe operator was asked and did not allow it: " why)))

(defn- ask-operator
  "Ok with the evidence of the operator's yes (guard.consent), or a refusal
   naming its reason. A bare ok from a channel is not a yes, nor is a port's
   `{:ok :granted}` without `:approved-via`. `record`, when given, is told of
   the ask (guard.consent-ledger); `base` says what was asked."
  [consent request record base surface-of]
  (cledger/ask! record consent request base surface-of))

(defn- ask-base
  "What a floor ask of `decision` on `event` asked for, for the consent
   ledger. :asked-by-source says how the asker's id was resolved (the
   transport's :agent/id-source), never that it was verified."
  [decision event]
  {:kind     :ask
   :asked-by (some-> (or (:agent/id event) (:session/id event)) str)
   :asked-by-source (cond
                      (:agent/id event) (let [s (:agent/id-source event)]
                                          (if (keyword? s) s :claimed))
                      (:session/id event) :session
                      :else :claimed)
   :session  (some-> (:session/id event) str)
   :rule     (:guard/rule-id decision)
   :tool     (tool-key (:tool/name event))
   :reason   (some-> (:guard/reason decision) str str/split-lines first)})

(def session-grant-rules
  "Rules whose operator yes grants the PROJECT for the rest of the session,
   not just the one call."
  #{:guard/session-project-scope})

(defn- session-grant-for
  "The session grant {:session sid :projects #{id ...}} a yes to `decision`
   on `event` earns, or nil: only a rule in `session-grant-rules`, only an
   event carrying a session id, only when `projects-of` names the projects."
  [decision event projects-of]
  (let [sid (:session/id event)]
    (when (and projects-of
               (contains? session-grant-rules (:guard/rule-id decision))
               (string? sid) (not (str/blank? sid)))
      (when-let [ps (not-empty (try (projects-of decision event)
                                    (catch Exception _unjudged nil)))]
        {:session sid :projects (set ps)}))))

(defn floor-seen?
  "True when a native asker's yes to the call `event` describes can reach the
   guard: the call is a hive MCP tool, so the prompted call arrives at the MCP
   floor, or it carries a tool-use id, so the harness's PostToolUse of that
   same call reports it ran (`observe-post-tool!`). Any other prompt is
   answered where the guard never sees it."
  [event]
  (boolean (or (some-> (:tool/name event) str (str/starts-with? "mcp__hive__"))
               (let [uid (:tool/use-id event)]
                 (and (string? uid) (not (str/blank? uid)))))))

(m/=> floor-seen? [:=> [:cat [:map {:closed false}]] :boolean])

(def per-call-note
  "What a native prompt for a session-grant rule says when the yes is unseen."
  (str "A yes here covers this one call only: the guard never sees an answer "
       "to a prompt for this tool, so it cannot grant the project for the "
       "session. A yes to a hive MCP call into the project does grant it for "
       "the rest of this session; to allow the project for good, add its id "
       "to :match/allow-projects in the rule's memory entry."))

(def session-note
  "What a native prompt for a session-grant rule says when the yes is seen."
  "A yes allows that project for the rest of this session.")

(def one-call-askers
  "Native askers whose prompt says that a yes is for one call, whichever tool
   was prompted for."
  #{:antigravity})

(def one-call-note
  "What the prompt of a `one-call-askers` harness says for a session-grant rule."
  "A yes here covers this one call only. It never grants the project for the session.")

(defn- with-grant-note
  "Tell the operator exactly what a yes grants. Native answers to non-MCP
   tools are unseen; IConsent answers are observed directly."
  [decision event grant native?]
  (if (contains? session-grant-rules (:guard/rule-id decision))
    (update decision :guard/reason
            (fn [reason]
              (str reason "\n\n"
                   (cond
                     (nil? grant) "A yes covers this call only: no session and project permission can be inferred."
                     (and native? (contains? one-call-askers (:guard/harness event))) one-call-note
                     (or (not native?) (floor-seen? event)) session-note
                     :else per-call-note)
                   (when grant
                     (str "\nFor an explicit project permission, ask with: "
                          (route/call "permission" [[:session (:session grant)]
                                                    [:project (first (sort (:projects grant)))]
                                                    [:duration "session"]
                                                    [:reason "<why>"]])
                          "; or use minutes=120 for a timed permission. "
                          "Only the operator's yes grants it.")))))
    decision))

(defn- remember-permitted!
  "Forward one already-permitted native call to the floor. The handoff may
   not outlive its shortest timed permission or become a new session grant."
  [fp now ttl-ms {:keys [session projects] :as grant}]
  (let [expiry (reduce min Long/MAX_VALUE
                       (keep #(get-in @project-grants* [[session %] :expires-at]) projects))
        ttl (min ttl-ms (- expiry now))]
    (remember-ask! fp now ttl (assoc grant :existing? true))))

;;; ---------------------------------------------------------------------------
;;; The ask sense: a native prompt announced outside the pane
;;; ---------------------------------------------------------------------------
;;
;; A native asker's prompt (Claude Code's own permission dialog) is answered
;; in the pane and nowhere else, so a coordinator whose pane waits on it was
;; found only by scraping screens. Each
;; such prompt is therefore also handed, ONCE, to the `:on-native-ask` port
;; as one sense of the existing sixth-sense ask class (event type :ask). The
;; port is an opt like :consent; the addon wires `shout-to-hivemind`, a test
;; hands in a recording stub. The port never changes the verdict: a port that
;; throws is logged and the ask proceeds exactly as without one.

(def ^:private sense-reason-chars 160)

(def ^:private verb-re
  ;; What a hive MCP tool's `command` input looks like when it names its
  ;; dispatch verb ("query", "carto search", "plan-to-kanban"): up to three
  ;; words of letters joined by - or _. Anything else (digits, free text, a
  ;; path, a value) is not carried.
  #"^[a-z]+(?:[-_][a-z]+)*(?: [a-z]+(?:[-_][a-z]+)*){0,2}$")

(def ^:private free-text-hive-tools
  ;; hive tools whose `command`/input is free text, not a dispatch verb:
  ;; bash's `command` is the shell line itself; clojure_eval carries code.
  #{"mcp__hive__bash" "mcp__hive__clojure_eval"})

(defn- command-verb
  "The verb of a hive MCP tool call `event` describes (its `command` input),
   or nil: only a `mcp__hive__*` tool's, whose `command` is a dispatch verb,
   and only when it reads as one. A hive tool in `free-text-hive-tools`, and
   any other tool (a shell line, a third-party MCP tool's argument), has
   tool input there, which is never carried."
  [event]
  (when (let [t (some-> (:tool/name event) str)]
          (and t (str/starts-with? t "mcp__hive__")
               (not (contains? free-text-hive-tools t))))
    (let [in (:tool/input event)
          c  (or (get in "command") (get in :command))]
      (when (and (string? c) (re-matches verb-re c)) c))))

(defn- one-line [s n]
  (let [l (some-> s str str/split-lines first str/trim)]
    (when-not (str/blank? l)
      (if (> (count l) n) (str (subs l 0 (- n 3)) "...") l))))

(defn ask-sense
  "The sense a native prompt of `decision` on `event` is announced as:
   {:agent-id :event-type :ask :message :data}. `projects` are the project
   ids the call was judged to reach. Pure.

   Carried, and why each is safe to leave the pane:
     :session / :agent  ids the harness stamped (who waits); no credential.
     :harness           a harness keyword's name.
     :rule-id           the rule's id, public policy.
     :projects          project ids, the same ids every memory entry carries.
     :tool              the tool's name without its mcp__ prefix.
     :command           an MCP tool's verb only (`command-verb`); never a
                        shell command line, never free text.
     :tool-use-id       the harness's opaque id of the call.
     :reason            the FIRST line of the rule's own reason, capped: the
                        rule's text, written before any event detail is
                        appended below it.
     :directory         the session's cwd, so the host resolves its project.
   NOT carried: the tool input, the call preview, the grant note."
  [decision event projects]
  (let [rule    (or (some-> (:guard/rule-id decision) key-text) "unnamed rule")
        sid     (some-> (:session/id event) str not-empty)
        aid     (some-> (:agent/id event) str not-empty)
        harness (some-> (:guard/harness event) name)
        tool    (tool-key (:tool/name event))
        verb    (command-verb event)
        ps      (vec (sort (map str projects)))
        reason  (one-line (:guard/reason decision) sense-reason-chars)
        data    (cond-> {:kind :guard/native-ask :rule-id rule :projects ps
                         :deliberate? true}
                  sid     (assoc :session sid)
                  aid     (assoc :agent aid)
                  harness (assoc :harness harness)
                  tool    (assoc :tool tool)
                  verb    (assoc :command verb)
                  (:tool/use-id event) (assoc :tool-use-id (:tool/use-id event))
                  reason  (assoc :reason reason)
                  (string? (:cwd event)) (assoc :directory (:cwd event)))]
    {:agent-id   (or aid sid "hive-guard")
     :event-type :ask
     :message    (str "guard ask waiting in the " (or harness "harness") " prompt: "
                      "session " (or sid "?") (when aid (str " (agent " aid ")"))
                      ", rule " rule
                      (when (seq ps) (str ", project " (str/join "," ps)))
                      ", call " (or tool "?") (when verb (str " " verb))
                      (when reason (str ": " reason)))
     :data       data}))

(m/=> ask-sense [:=> [:cat [:map {:closed false}] [:map {:closed false}] [:maybe [:sequential :any]]]
                 [:map [:agent-id :string] [:event-type [:= :ask]] [:message :string] [:data :map]]])

(def sense-queue-capacity
  "How many ask senses may wait behind the one being shouted. A sense is worth
   having only while the prompt still waits, so past this they are dropped."
  64)

(defonce ^:private sense-executor
  ;; ONE daemon thread and a bounded queue; a full queue drops the sense
  ;; (DiscardPolicy). A hung host shout therefore holds one thread, never one
  ;; per ask, and never slows the hook.
  (delay
    (java.util.concurrent.ThreadPoolExecutor.
     1 1 0 java.util.concurrent.TimeUnit/MILLISECONDS
     (java.util.concurrent.ArrayBlockingQueue. (int sense-queue-capacity))
     (reify java.util.concurrent.ThreadFactory
       (newThread [_ r]
         (doto (Thread. ^Runnable r "guard-ask-sense") (.setDaemon true))))
     (java.util.concurrent.ThreadPoolExecutor$DiscardPolicy.))))

(defn shout-emitter
  "An `:on-native-ask` port over `shout-fn`, (fn [agent-id event-type data]),
   e.g. hive-mcp.hivemind.core/shout!. The shout runs OFF the hook's thread,
   on `sense-executor`: one thread, at most `sense-queue-capacity` senses
   waiting, any more dropped. The port answers a promise at once, delivered
   shout-fn's answer, or nil when it threw (logged, never rethrown); a
   dropped sense's promise is never delivered."
  [shout-fn]
  (fn [{:keys [agent-id event-type message data]}]
    (let [p (promise)]
      (.execute ^java.util.concurrent.Executor @sense-executor
                ^Runnable
                (fn []
                  (deliver p (try (shout-fn agent-id event-type (assoc data :message message))
                                  (catch Throwable t
                                    (log/warn t "guard: the ask sense could not be shouted; the ask stands")
                                    nil)))))
      p)))

(def ^:private AskSense
  "What `ask-sense` builds and an `:on-native-ask` port is handed."
  [:map [:agent-id :string] [:event-type [:= :ask]] [:message :string] [:data :map]])

(m/=> shout-emitter [:=> [:cat [:=> [:cat :string :keyword :map] :any]]
                     [:=> [:cat AskSense] [:fn {:error/message "should be a promise"}
                                           #(instance? clojure.lang.IPending %)]]])

(def shout-to-hivemind
  "The production `:on-native-ask` port: the host's hivemind shout, through
   the soft seam hive-knowledge.host.swarm/shout! (an absent host answers an
   error Result, which is dropped)."
  (shout-emitter (fn [a t d] (swarm/shout! a t d))))

(defn ask-identity
  "Which ask `event` is: [session (else agent) id, call id], the call id
   being the harness's tool-use id, else `fingerprint` of the call. The same
   hook re-entered for one call has the same identity. Pure."
  [event]
  [(or (some-> (:session/id event) str not-empty) (some-> (:agent/id event) str) "")
   (or (some-> (:tool/use-id event) str not-empty) (str "fp:" (fingerprint event)))])

(m/=> ask-identity [:=> [:cat [:map {:closed false}]] [:tuple :string :string]])

(def default-announce-cap
  "Most ask identities remembered at once for dedup, beside the TTL. Past it
   the identity expiring soonest is forgotten."
  4096)

(defn announced-count
  "How many ask identities are remembered for dedup now."
  []
  (count @announced*))

(m/=> announced-count [:=> [:cat] nat-int?])

(defn- first-announce!
  "True exactly once per `ask-identity` within `ttl-ms` of `now`, remembering
   at most `cap` identities."
  [k now ttl-ms cap]
  (let [[old _] (swap-vals! announced*
                            (fn [m]
                              (let [m (into {} (filter (fn [[_ exp]] (> (long exp) (long now)))) m)]
                                (cond
                                  (contains? m k) m
                                  (>= (count m) (long cap))
                                  (-> (dissoc m (key (apply min-key (comp long val) m)))
                                      (assoc k (+ (long now) (long ttl-ms))))
                                  :else (assoc m k (+ (long now) (long ttl-ms)))))))]
    (not (some-> (get old k) long (> (long now))))))

(defn- announce-native-ask!
  "Hand the native prompt of `decision` on `event` to `port`, once per
   `ask-identity`. Only a prompt the harness actually shows: a tool call
   (`:pre-tool`, or no phase), never a Stop, which cannot prompt. Total: a
   port that throws is logged and swallowed. The port is called ON THE HOOK
   THREAD: it must not block (`shout-emitter` hands its work to its own
   bounded thread). Returns nil."
  [port decision event projects now ttl-ms cap]
  (when (and port (contains? #{:pre-tool nil} (:guard/phase event)))
    (try
      (when (first-announce! (ask-identity event) now ttl-ms cap)
        (port (ask-sense decision event projects)))
      (catch Throwable t
        (log/warn t "guard: the native-ask port failed; the ask stands"
                  {:rule (:guard/rule-id decision)}))))
  nil)

(defn resolve-ask
  "Resolve an ask with a session/project permission, native prompt or IConsent.
   Other verdicts pass unchanged. opts: :native-askers, :consent, :now (epoch
   ms), :ttl-ms (native handoff window), :pending-ttl-ms (how long a native
   prompt waits for its PostToolUse, default `default-pending-ttl-ms`),
   :projects-of (decision,event -> ids), :on-native-ask (sense -> any, told
   once per `ask-identity` of each native prompt, see `ask-sense`; called on
   the hook thread, so it must not block; its failure never changes the
   answer), :announce-cap (identities kept for that dedup, default
   `default-announce-cap`). Only project-scope asks can reuse
   permissions. A native prompt grants nothing and allows nothing by itself:
   its record is written by whoever feeds the hook transport, so it is no
   proof that a person answered. When its MCP call reaches the floor, that
   call is asked through IConsent like any other, unless the record was made
   by `remember-permitted!` for a permission granted with Evidence that still
   holds (review 20261204195452-7e756fa9). A :post-tool event only spends the
   pending record (`observe-post-tool!`).
   A call reaching scope `all` names no grantable project, so it never grants."
  [decision event {:keys [native-askers consent now ttl-ms pending-ttl-ms projects-of on-native-ask
                          announce-cap record surface-of]
                   :or {native-askers default-native-askers
                        ttl-ms default-grant-ttl-ms
                        pending-ttl-ms default-pending-ttl-ms
                        announce-cap default-announce-cap}}]
  (when (= :post-tool (:guard/phase event))
    (observe-post-tool! event now native-askers))
  (if-not (gd/asks? decision)
    decision
    (let [fp (fingerprint event)
          grant (session-grant-for decision event projects-of)]
      (cond
        (and grant (session-granted? grant now))
        (do (when (contains? native-askers (:guard/harness event))
              (remember-permitted! fp now ttl-ms grant))
            (granted decision :session))

        (contains? native-askers (:guard/harness event))
        (do (remember-ask! fp now ttl-ms (yes-sessions decision event grant))
            (when grant
              (remember-pending! (:tool/use-id event) (tool-key (:tool/name event))
                                 grant now pending-ttl-ms))
            (announce-native-ask! on-native-ask decision event
                                  (or (:projects grant)
                                      (when projects-of
                                        (try (projects-of decision event)
                                             (catch Exception _unjudged nil))))
                                  now pending-ttl-ms announce-cap)
            (with-grant-note decision event grant true))

        :else
        ;; The record of a native prompt is NOT proof that a person answered:
        ;; whoever feeds the hook transport writes it, naming any session
        ;; (review 20261204195452-7e756fa9). It allows a call only when
        ;; `remember-permitted!` made it for a permission granted with
        ;; Evidence that still holds now. Any other record is spent and the
        ;; floor asks the operator. A native record never tells a yes hook.
        (let [rec (take-ask! fp now)]
          (if (and rec (get-in rec [:grant :existing?]) (session-granted? (:grant rec) now))
            (granted decision :harness-prompt)
            (let [res (ask-operator consent (consent-request (with-grant-note decision event grant false) event)
                                    record (ask-base decision event) surface-of)
                  via (when (r/ok? res) (evidence/approved-via (:ok res)))]
              (if (and (r/ok? res) (evidence/valid-evidence? (:ok res)) via)
                (do (grant-session! grant now (:ok res))
                    (told-yes! decision event nil now)
                    (assoc (granted decision (consent/channel consent))
                           :guard/consent (:ok res)
                           :guard/approved-via via))
                (refused (with-grant-note decision event grant false)
                         (or (:message res) (some-> (:error res) name) "no answer"))))))))))

(m/=> resolve-ask [:=> [:cat [:map {:closed false}] [:map {:closed false}] [:map {:closed false}]] [:map {:closed false}]])
