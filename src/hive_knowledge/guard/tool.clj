;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.tool
  "The `guard` MCP tool: the guard seam over MCP, for a harness that cannot
   call `decide` in-process. dirge's embedded addon isolate is one: its only
   way into this JVM is an MCP call, so its hook handler asks here instead of
   spawning a bb dispatcher that reaches the seam by raw nREPL eval.

   Commands:
     decide {harness payload deadline_ms?}
            -> {:answer hook-json :enforcing? bool :gap reason?}
     status {} -> the guard's `status`.

   FAIL-OPEN, like every guard entry point. A missing seam, a throw, a gap,
   a payload that is not a map, or no answer within the deadline all answer
   `:answer {}`, a Claude-style hook's \"no verdict, allowed\", and name why
   under `:gap`. `:answer` carries only the wire keys such a hook reads, so a
   harness can hand it on as the hook's stdout.

   The root is not in the default visible tool set, so models never see it;
   it stays callable by name, which is all a hook handler needs. A model
   that must ASK (a waiver, a project permission) cannot load a hidden root,
   so `request-commands` offers those two verbs again on the visible route
   (guard.request-route): `project command=\"guard waiver\"` and
   `project command=\"guard permission\"`. Same answers, same consent."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [malli.core :as m]
            [hive-knowledge.guard.consent :as consent]
            [hive-knowledge.guard.permission :as permission]
            [hive-knowledge.guard.request-route :as route]))

(def answer-keys
  "The hook-JSON keys a harness reads from an encoded decision. The rest is
   the guard's own bookkeeping."
  [:hookSpecificOutput :decision :reason :systemMessage :injectSteps :terminationBehavior :overwrite :permissionOverrides :overwriteResult])

(def default-deadline-ms
  "How long `decide` may take before the moment is allowed unjudged. The
   same budget the bb dispatcher gives its nREPL eval."
  5000)

(def max-deadline-ms 30000)

(defn harness-key
  "`h` as a harness id. Blank or absent means :dirge, the harness this tool
   was built for."
  [h]
  (cond
    (keyword? h)                          h
    (and (string? h) (not (str/blank? h))) (keyword (str/replace (str/trim h) #"^:" ""))
    :else                                 :dirge))

(m/=> harness-key [:=> [:cat :any] :keyword])

(defn deadline
  "`t` (ms, number or numeric string) clamped to [1, max-deadline-ms];
   the default when absent or unreadable."
  [t]
  (let [t (cond (number? t) (long t)
                (string? t) (parse-long (str/trim t))
                :else       nil)]
    (-> (or t default-deadline-ms) (max 1) (min max-deadline-ms))))

(m/=> deadline [:=> [:cat :any] :int])

(def fail-closed-answer
  "The hook-JSON a harness reads as REFUSE, in every shape one reads: Claude
   Code's `hookSpecificOutput` (codex, dirge), kimi's exit code and message,
   opencode's `:status`. Same bytes as `hive-knowledge.guard.addon`'s
   `fail-closed-raw`, written here so this namespace needs no guard to answer."
  {:hookSpecificOutput
   {:hookEventName      "PreToolUse"
    :permissionDecision "deny"
    :permissionDecisionReason
    "REFUSED by the hive guard.\n\nguard error, refused — the guard failed while judging this call, so the call was not allowed.\nRule: :guard/error"}
   :decision     "block"
   :reason       "REFUSED by the hive guard.\n\nguard error, refused — the guard failed while judging this call, so the call was not allowed.\nRule: :guard/error"
   :status       "deny"
   :notice       "REFUSED by the hive guard.\n\nguard error, refused — the guard failed while judging this call, so the call was not allowed.\nRule: :guard/error"
   :kimi/exit    2
   :kimi/message "REFUSED by the hive guard.\n\nguard error, refused — the guard failed while judging this call, so the call was not allowed.\nRule: :guard/error"})

(defn- open
  "REFUSED, and why. FAIL CLOSED: `:answer` is `refusal-answer`, never `{}`.

   Until 2026-12-16 this answered `:answer {}` because a missing seam, a throw,
   a gap or a deadline were all read as \"no verdict, allowed\". Every harness
   reads `{}` as no decision and runs the call: a guard that could not judge
   ALLOWED the call it exists to judge."
  [gap & [detail]]
  (cond-> {:answer fail-closed-answer :enforcing? false :gap gap}
    detail (assoc :detail detail)))

(defn read-decision
  "What a harness gets for `decision`, the value `decide` returned. FAIL CLOSED:
   an unreadable decision or a gap is the REFUSAL, never `{}`."
  [decision]
  (cond
    (not (map? decision))  (open :unreadable-decision)
    (:guard/gap decision)  (open (:guard/gap decision))
    :else                  {:answer     (select-keys decision answer-keys)
                            :enforcing? (not (false? (:guard/enforcing? decision)))}))

(m/=> read-decision [:=> [:cat :any] [:map {:closed false}]])

(defn decide-answer
  "Judge `payload` for `harness` through `decide-fn`, waiting at most
   `deadline-ms`. Total: never throws, never blocks past the deadline."
  [decide-fn harness payload deadline-ms]
  (cond
    (nil? decide-fn)     (open :seam-absent)
    (not (map? payload)) (open :no-payload)
    :else
    (let [f (future
              (try
                (decide-fn harness payload)
                (catch Throwable t
                  {::threw (or (ex-message t) (str t))})))
          d (deref f deadline-ms ::late)]
      (cond
        (= ::late d)               (do (future-cancel f) (open :timeout))
        (and (map? d) (::threw d)) (open :decide-threw (::threw d))
        :else                      (read-decision d)))))

(m/=> decide-answer [:=> [:cat [:maybe ifn?] :keyword :any :int] [:map {:closed false}]])

(defn- reply
  [m & [error?]]
  (cond-> {:content [{:type "text" :text (json/generate-string m)}]}
    error? (assoc :isError true)))

(defn- kw-text [k] (when (some? k) (if (keyword? k) (subs (str k) 1) (str k))))

(defn- evidence-answer
  "What a grant tells the caller about the yes behind it."
  [ev]
  {:approver    (:consent/approver ev)
   :approved-via (kw-text (consent/approved-via ev))
   :channel     (kw-text (:consent/channel ev))
   :surface     (kw-text (:consent/surface ev))
   :asked-at    (:consent/asked-at ev)
   :answered-at (:consent/answered-at ev)})

(defn- refusal-answer
  "What a refusal `res` tells the caller: the error, the named reason, why."
  [res]
  (let [res (if (map? res) res {})]
    {:granted? false
     :error    (kw-text (:error res))
     :reason   (kw-text (or (:reason res) (:error res) :refused))
     :message  (:message res)}))

(defn waiver-answer
  "What the `waiver` command answers for `params`, asking through
   `request-waiver` ((fn [params] -> Result<waiver>)). Only the operator's yes
   (inside `request-waiver`) grants; the params are what the agent ASKS for.

   granted? true ONLY when the waiver carries `consent/Evidence` that a
   channel put the question to a person and got Allow; the answer then names
   the approver, the channel, the surface and when it was asked and answered.
   A result of any other shape is a refusal (:reason \"no-evidence\"). A
   refusal names its :reason (no-surface, declined, timeout, no-evidence, ...).
   Total: never throws."
  [request-waiver params]
  (if (nil? request-waiver)
    {:granted? false :error "waiver-unavailable" :reason "no-surface" :message "no waiver channel is mounted"}
    (let [res (try (request-waiver params)
                   (catch Throwable t {:error :guard/waiver-refused :reason :channel-failed
                                       :message (ex-message t)}))
          w   (when (map? res) (:ok res))
          ev  (when (map? w) (:waiver/consent w))]
      (cond
        (and (map? w) (consent/valid-evidence? ev))
        (merge (evidence-answer ev)
               {:granted?   true
                :session    (:waiver/session-id w)
                :rule       (let [r (:waiver/rule w)] (if (= :all r) "all" (subs (str r) 1)))
                :expires-at (:waiver/expires-at w)})

        (and (map? res) (contains? res :ok))
        {:granted? false :error "guard/waiver-refused" :reason "no-evidence"
         :message  "the waiver came back without evidence that the operator was asked and said yes; nothing is granted"}

        :else
        (refusal-answer res)))))

(m/=> waiver-answer [:=> [:cat [:maybe ifn?] [:map {:closed false}]] [:map {:closed false} [:granted? :boolean]]])

(defn- waiver-params
  "The `waiver` command's params from the tool call `p`: only the four the
   agent may ask with, plus any grant key it tried to set, so the seam can
   refuse that as a self-grant."
  [p]
  (merge (select-keys p [:granted_by :granted-by :granted_at :granted-at])
         {:session (:session p)
          :rule    (:rule p)
          :minutes (:minutes p)
          :reason  (:reason p)}))

(defn- permission-params
  "Drop only transport keys and command. Preserve unknown keys so validation
   refuses attempts to provide a grant rather than silently ignoring them."
  [p]
  (into {} (remove (fn [[k _]] (or (= k :command) (= k :agent_id) (= k :directory)
                                    (str/starts-with? (name k) "_")))) p))

(defn permission-answer
  "Request a permission through the injected consent seam. Never self-grants:
   granted? true only when the permission carries `consent/Evidence` of the
   operator's yes, and the answer names its approver and channel."
  [request-permission params]
  (let [res (try
              (if request-permission
                (request-permission params)
                {:error :guard/permission-unavailable :reason :no-surface
                 :message "no permission channel is mounted"})
              (catch Throwable e {:error :guard/permission-refused :reason :channel-failed
                                  :message (ex-message e)}))
          g   (when (map? res) (:ok res))]
    (cond
      (and (map? g) (consent/valid-evidence? (:consent g)))
      (merge (select-keys g [:session :project :duration :granted-at :expires-at])
             (evidence-answer (:consent g))
             {:granted? true})

      (and (map? res) (contains? res :ok))
      {:granted? false :error :guard/permission-refused :reason "no-evidence"
       :message "the permission came back without evidence that the operator was asked and said yes; nothing is granted"}

      :else
      (let [res (if (map? res) res {})]
        {:granted? false :error (:error res)
         :reason   (kw-text (or (:reason res) (:error res) :refused))
         :message  (:message res)}))))

(m/=> permission-answer [:=> [:cat [:maybe ifn?] [:map {:closed false}]]
                         [:or
                          [:map [:granted? [:= true]] [:session :string] [:project :string]
                           [:duration [:enum :session :timed]] [:granted-at :int] [:expires-at [:maybe :int]]
                           [:approver :string] [:channel :string] [:surface :string]]
                          [:map [:granted? [:= false]] [:error :any] [:reason :string] [:message [:maybe :string]]]]])

(defn tool-def
  "The `guard` tool over `decide` ((fn [harness raw])), `status` ((fn [])) and
   `request-waiver` ((fn [params] -> Result<waiver>)), injected so this
   namespace needs no addon and a test needs no guard."
  [{:keys [decide status request-waiver request-permission permissions revoke-permission native-harness?]
    :or   {native-harness? #{:claude-code :antigravity}}}]
  {:name        "guard"
   :description (str "The hive guard seam for hook harnesses. "
                     "decide: judge one hook payload ({harness, payload, deadline_ms?}) and answer "
                     "{answer, enforcing, gap?}, where answer is the Claude-style hook JSON to act on; "
                     "FAILS CLOSED: a missing seam, a throw, a gap or a deadline answers the REFUSAL "
                     "booked under a gap reason. status: the guard's state. "
                     "waiver: ASK the operator to stop a rule refusing in one session for a while "
                     "({session, rule (id or all), minutes <= 60, reason}); only their yes grants it, and it expires. "
                     "permission: ASK for access to one project in one session ({session, project, duration=session "
                     "or minutes=1..480, reason}). Reuses the operator's yes across tool calls. "
                     "permissions: list active project permissions. revoke-permission: remove one ({session, project}).")
   :inputSchema {:type       "object"
                 :properties {"command"     {:type "string" :enum ["decide" "status" "waiver" "permission" "permissions" "revoke-permission"]
                                             :description "decide (default), status, waiver, permission, permissions or revoke-permission"}
                              "harness"     {:type "string"
                                             :description "Projection that decodes the payload, e.g. dirge, claude-code. Default dirge."}
                              "payload"     {:type "object"
                                             :description "The harness's own hook payload (Claude hook JSON for dirge)."}
                              "deadline_ms" {:type "integer"
                                             :description "Longest decide may take before it is refused unjudged. Default 5000, max 30000."}
                              "session"     {:type "string" :description "[permission/waiver/revoke-permission] the session id the guard reason named"}
                              "project"     {:type "string" :description "[permission/revoke-permission] one project id, e.g. hive-assay"}
                              "duration"    {:type "string" :enum ["session" "timed"] :description "[permission] session (default) or timed (requires minutes)"}
                              "rule"        {:type "string" :description "[waiver] the rule id the deny reason named, or all"}
                              "minutes"     {:type "integer" :description "[permission/waiver] duration in minutes: a waiver at most 60 (longer is capped), a permission at most 480. For permission, omit to request the session."}
                              "reason"      {:type "string" :description "[permission/waiver] why access is needed; shown to the operator"}}
                 :required   []}
   :handler     (fn [params]
                  (let [p       (walk/keywordize-keys (or params {}))
                        command (some-> (:command p) name str/lower-case)]
                    (case (or command "decide")
                      "decide" (let [h (harness-key (:harness p))]
                                 (if (try (boolean (native-harness? h)) (catch Throwable _ true))
                                   ;; A native asker's hook is decided in process. Over MCP,
                                   ;; anyone who can call this tool could forge the prompt
                                   ;; that resolve-ask records as asked (review
                                   ;; 20261204185354-1ce6b7a8, step 4): nothing is recorded.
                                   (reply {:answer fail-closed-answer :enforcing? true :gap :native-harness-refused})
                                   (reply (try
                                            (decide-answer decide h (:payload p) (deadline (:deadline_ms p)))
                                            (catch Throwable t
                                              (open :tool-threw (ex-message t)))))))
                      "permission" (let [a (permission-answer request-permission (permission-params p))]
                                     (reply a (not (:granted? a))))
                      "permissions" (reply {:permissions (if permissions (permissions) [])})
                      "revoke-permission" (let [res (permission/target p)]
                                            (if (and (:ok res) revoke-permission)
                                              (do (revoke-permission (:session p) (:project p))
                                                  (reply {:revoked? true :session (:session p) :project (:project p)}))
                                              (reply {:revoked? false :error (or (:message res) "permission channel unavailable")} true)))
                      "status" (try
                                 (reply (status))
                                 (catch Throwable t
                                   (reply {:error (ex-message t)} true)))
                      "waiver" (let [a (waiver-answer request-waiver (waiver-params p))]
                                 (reply a (not (:granted? a))))
                      (reply {:error (str "unknown guard command: " command)} true))))})

(m/=> tool-def [:=> [:cat [:map {:closed false}]] [:map {:closed false} [:name :string] [:handler ifn?]]])

(def request-params
  "The params the request verbs take, declared on their contribution: the
   host forwards a contributed verb only the params it declares, and
   advertises them on the root's schema."
  {"session"  {:type "string" :description "[guard waiver|permission] the session id the refusal named"}
   "rule"     {:type "string" :description "[guard waiver] the rule id the refusal named, or all"}
   "minutes"  {:type "integer" :description "[guard waiver|permission] how long: a waiver at most 60 (a longer ask is capped), a permission 1..480; omit a permission's minutes to ask for the rest of the session"}
   "reason"   {:type "string" :description "[guard waiver|permission] one line on why it is needed; the operator reads it"}
   "project"  {:type "string" :description "[guard permission] one project id, e.g. hive-assay"}
   "duration" {:type "string" :enum ["session" "timed"] :description "[guard permission] session (default) or timed (requires minutes)"}})

(defn- text-reply
  "A request verb's answer `m` as the host's text result, flagged an error
   when it did not grant."
  [m]
  (cond-> {:type "text" :text (json/generate-string m)}
    (not (:granted? m)) (assoc :isError true)))

(defn request-commands
  "The REQUEST verbs of this tool as a hive-addon command contribution for
   `route/root`: {route/subdomain {:handler {verb handler} :description
   :params}}. `deps` are `tool-def`'s; only :request-waiver and
   :request-permission are read.

   Each verb answers through the same `waiver-answer` / `permission-answer`
   as `guard command=<verb>`, so the visible spelling and the hidden one
   cannot disagree. Asking grants nothing: only the operator's yes, given to
   the consent channel inside `request-waiver` / `request-permission`, does.
   Total: never throws."
  [{:keys [request-waiver request-permission]}]
  (let [answer {"waiver"     #(waiver-answer request-waiver (waiver-params %))
                "permission" #(permission-answer request-permission (permission-params %))}]
    {route/subdomain
     {:handler     (into {}
                         (map (fn [verb]
                                [(keyword verb)
                                 (fn [params]
                                   (text-reply ((answer verb) (walk/keywordize-keys (or params {})))))]))
                         route/verbs)
      :description (str "ASK the operator, through the guard's consent channel, to lift a guard refusal "
                        "for one session. waiver {session, rule (id or all), minutes <= 60, reason}: that "
                        "rule stops refusing that session until it expires. permission {session, project, "
                        "duration=session | minutes=1..480, reason}: that session may reach that project. "
                        "Only the operator's explicit yes grants; no, no answer, a timeout or no channel refuses.")
      :params      request-params}}))

(m/=> request-commands [:=> [:cat [:map {:closed false}]]
                        [:map-of :string [:map {:closed false}
                                          [:handler [:map-of :keyword ifn?]]
                                          [:description :string]
                                          [:params :map]]]])
