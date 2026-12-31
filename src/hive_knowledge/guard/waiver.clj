;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.waiver
  "Session-scoped, expiring, HUMAN-granted guard waivers. Pure.

   The operator, 2026-09-24: \"There should be a per-session question the agent can
   ask, in case something broke, and they can write/edit/etc; this should
   expire and be re-given.\" (an earlier bug report, design an earlier design decision).

   A WAIVER says: for session S, rule R (or every waivable rule, `:all`) does
   not refuse until `expires-at`. It is a value; a STORE is a plain map
   `{[session-id rule] waiver}`; every function here takes the store and the
   clock reading `now` (epoch ms) and returns a new value. No atoms, no
   clock, no IO: the choke point (`hive-knowledge.guard.addon/apply-mode`,
   the only place a :deny becomes an :allow) owns the state and the clock.

   WHO MAY GRANT. Only a human. `grant` refuses any request whose
   `:granted-by` is not `:human`. The agent can only ASK: `agent-request`
   shape-checks what it asks for and refuses one that names who grants it,
   and the addon puts it to the operator as an IConsent `:guard-ask`
   (`consent-request`); only an explicit yes stamps `:granted-by :human`.
   `grant-command` is the human's own shell form, and `self-grant-rule` is
   the guard rule that denies the agent's OWN tool calls to it.
   `unwaivable-rules` keeps that rule out of any waiver, `:all` included, so a
   waiver can never be used to remove the rule that protects waivers.

   WHAT A WAIVER DOES. `waive` downgrades a :deny to an :allow and nothing
   else: an :ask, a :warn or an :allow passes untouched. The downgraded
   decision keeps `:guard/enforcing? true` (the guard DID judge it; an earlier design decision), and adds `:guard/waived? true`,
   `:guard/would-verdict :deny` and the waiver that let it through, so a
   ledger or a reader can tell a waived call from a judged-allowed one.

   EXPIRY. A waiver is active while `now` < `expires-at`; at `expires-at` it
   is gone and the rule refuses again, which is the point: the agent asks the
   human again. `max-ttl-ms` caps what a grant may ask for."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-spi.guard.decision :as gd]
            [malli.core :as m]
            [hive-knowledge.guard.consent :as consent]
            [hive-knowledge.guard.request-route :as route]))

(def max-ttl-ms
  "Longest a single grant may last: 8 hours. A waiver that does not run out
   is a rule that was deleted without saying so."
  (* 8 60 60 1000))

(def default-ttl-ms
  "How long a grant lasts when the human names no duration: 15 minutes."
  (* 15 60 1000))

(def max-request-minutes
  "Longest waiver an AGENT may ask for: 60 minutes. A longer ask is capped
   before the operator is asked, so the prompt names the capped duration and
   their yes covers exactly what is installed. The human's own grant command
   keeps `max-ttl-ms`."
  60)

(def self-grant-rule-id
  "Id of the rule that refuses the agent's own calls to the grant command."
  :guard/waiver-no-self-grant)

(def unwaivable-rules
  "Rule ids no waiver covers, whatever it names, `:all` included."
  #{self-grant-rule-id})

(def Waiver
  "A waiver value."
  (m/schema [:map {:closed false}
             [:waiver/session-id :string]
             [:waiver/rule :keyword]
             [:waiver/granted-by :string]
             [:waiver/approved-via :keyword]
             [:waiver/consent consent/Evidence]
             [:waiver/granted-at :int]
             [:waiver/expires-at :int]]))

(def WaiverStore
  "{[session-id rule] waiver}."
  (m/schema [:map-of [:tuple :string :keyword] Waiver]))

(def Decision
  "A GuardDecision, judged on its :guard/* keys."
  (m/schema [:map {:closed false}]))

(def grant-command-name
  "The script the human runs to grant a waiver."
  "hive-guard-grant")

(defn grant-command
  "The exact command line that grants `rule` (a rule id keyword, or `:all`) to
   `session-id` for `minutes`. Deny reasons quote it. Pure."
  [session-id rule minutes]
  (str grant-command-name " " session-id " "
       (if (= :all rule)
         "all"
         (str/replace (str rule) #"^:" ""))
       " " minutes))

(m/=> grant-command [:=> [:cat :string :keyword [:or :int :string]] :string])

(def self-grant-rule
  "The guard rule (hive-spi GuardRule data) denying an agent's own tool calls
   whose input names the grant command. The human's `!` shell escape reaches
   no pre-tool hook, so it is not caught; the agent's Bash and MCP bash
   calls are."
  {:rule/id        self-grant-rule-id
   :rule/phases    #{:pre-tool}
   :rule/match     {:match/tool          ["Bash" "mcp__hive__bash"]
                    :match/input-pattern grant-command-name}
   :rule/verdict   :deny
   :rule/reason    (str "a guard waiver is granted by the human, never by an agent. Ask the user to run `"
                        grant-command-name " <session> <rule> <minutes>` themself (the `!` prefix).")})

;;; ---------------------------------------------------------------------------
;;; The value

(defn waiver
  "A waiver value, unvalidated (see `grant`). The approver is the one the
   consent evidence names. Pure."
  [{:keys [session-id rule consent]} now ttl-ms]
  {:waiver/session-id session-id
   :waiver/rule       rule
   :waiver/granted-by (:consent/approver consent)
   :waiver/approved-via (consent/approved-via consent)
   :waiver/consent    consent
   :waiver/granted-at (long now)
   :waiver/expires-at (+ (long now) (long ttl-ms))})

(m/=> waiver [:=> [:cat [:map {:closed false}] :int :int] Waiver])

(defn active?
  "True while `now` is before the waiver's expiry. A nil waiver is not active.
   Pure."
  [w now]
  (boolean (and w (< (long now) (long (:waiver/expires-at w))))))

(m/=> active? [:=> [:cat [:maybe Waiver] :int] :boolean])

(defn expired?
  "True when `w` exists and `now` has reached its expiry. Pure."
  [w now]
  (boolean (and w (not (active? w now)))))

(m/=> expired? [:=> [:cat [:maybe Waiver] :int] :boolean])

(def ^:private uuid-session-re
  #"(?i)^([0-9a-f]{8})-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$")

(def ^:private coordinator-session-re
  #"(?i)^coordinator:([0-9a-f]{8})$")

(defn session-key
  "The canonical key one session is stored under. A Claude Code session is
   seen by two seams under two ids: the PreToolUse hook names the session
   UUID (`343508da-c714-...`), the in-JVM :mcp seam names
   `coordinator:343508da`, the UUID's first 8 hex. Both canonicalize to the
   8 hex, so one operator yes covers both seams of the same session
. Any other id is its own key,
   unchanged. Pure."
  [session-id]
  (if (string? session-id)
    (let [s (str/trim session-id)]
      (if-let [[_ hex] (or (re-matches uuid-session-re s)
                           (re-matches coordinator-session-re s))]
        (str/lower-case hex)
        s))
    session-id))

(m/=> session-key [:=> [:cat [:maybe :string]] [:maybe :string]])

(defn- store-key [session-id rule] [(session-key session-id) rule])

(defn- refuse [error message data]
  (r/err error (assoc data :message message)))

(defn validate-shape
  "Ok with the request normalised (`:ttl-ms` defaulted), or an err naming what
   is wrong with WHAT it asks for. Says nothing about who grants it. Pure.

   A request is {:session-id non-blank string, :rule keyword or :all,
   :ttl-ms positive integer <= `max-ttl-ms` (default `default-ttl-ms`)}."
  [{:keys [session-id rule ttl-ms] :as req}]
  (let [ttl (if (nil? ttl-ms) default-ttl-ms ttl-ms)]
    (cond
      (not (and (string? session-id) (not (str/blank? session-id))))
      (refuse :guard/waiver-invalid "a waiver names a session" {:session-id session-id})

      (not (or (= :all rule) (keyword? rule)))
      (refuse :guard/waiver-invalid "a waiver names a rule id or :all" {:rule rule})

      (contains? unwaivable-rules rule)
      (refuse :guard/waiver-unwaivable
              (str "rule " rule " protects the waiver mechanism and cannot be waived")
              {:rule rule})

      (not (and (integer? ttl) (pos? ttl)))
      (refuse :guard/waiver-invalid "ttl must be a positive number of milliseconds" {:ttl-ms ttl})

      (> ttl max-ttl-ms)
      (refuse :guard/waiver-invalid
              (str "ttl exceeds the " max-ttl-ms " ms ceiling; re-grant when it runs out")
              {:ttl-ms ttl})

      :else (r/ok (assoc req :ttl-ms ttl)))))

(m/=> validate-shape [:=> [:cat [:map {:closed false}]] :any])

(defn validate-request
  "Ok with the request normalised, or an err. Pure.

   `validate-shape` plus `:consent`, the `consent/Evidence` that a consent
   channel put the question to a person and got Allow. A request without
   valid evidence (a literal `:granted-by`, whatever its value, proves
   nothing) is refused as a self-grant, before any other check."
  [{:keys [consent granted-by] :as req}]
  (if-not (consent/valid-evidence? consent)
    (refuse :guard/waiver-self-grant
            "a guard waiver is granted only on evidence that the operator was asked and said yes"
            {:granted-by granted-by})
    (validate-shape (dissoc req :granted-by))))

(m/=> validate-request [:=> [:cat [:map {:closed false}]] :any])

(defn parse-rule
  "`x` (a keyword, \"all\", \":ns/name\" or \"ns/name\") as a rule id or `:all`;
   nil when it names nothing. Pure."
  [x]
  (cond
    (keyword? x) x
    (and (string? x) (not (str/blank? x)))
    (let [t (str/replace (str/trim x) #"^:" "")]
      (if (= "all" t) :all (keyword t)))
    :else nil))

(m/=> parse-rule [:=> [:cat :any] [:maybe :keyword]])

(def grant-keys
  "Request keys only the operator's answer may supply. An agent request that
   carries any of them is a self-grant attempt."
  #{:granted-by :granted_by :granted-at :granted_at})

(defn agent-request
  "Ok with the waiver an AGENT asks for, shape-checked and NOT granted; or an
   err. `params` is {:session :rule :minutes :reason}: the rule as
   `parse-rule` reads it, minutes a positive integer (default
   `default-ttl-ms`) CAPPED at `max-request-minutes`, reason the line the
   operator reads. A request naming who grants it (`grant-keys`) is refused
   as a self-grant: the grant is the operator's answer, never a parameter.
   Pure."
  [{:keys [session rule minutes reason] :as params}]
  (let [mins (cond (integer? minutes) minutes
                   (string? minutes)  (parse-long (str/trim minutes))
                   :else              nil)]
    (cond
      (some #(contains? params %) grant-keys)
      (refuse :guard/waiver-self-grant
              "a guard waiver is the operator's answer; an agent cannot say who granted it"
              {:params (select-keys params grant-keys)})

      (not (and (string? reason) (not (str/blank? reason))))
      (refuse :guard/waiver-invalid "a waiver request says in one line why it is needed" {})

      (and (some? minutes) (not (and mins (pos? (long mins)))))
      (refuse :guard/waiver-invalid "minutes must be a positive integer" {:minutes minutes})

      :else
      (let [v (validate-shape {:session-id session
                               :rule       (parse-rule rule)
                               :ttl-ms     (some-> mins (min max-request-minutes) (* 60000) long)})]
        (if (r/ok? v)
          (r/ok (assoc (:ok v) :reason reason))
          v)))))

(m/=> agent-request [:=> [:cat [:map {:closed false}]] :any])

(defn consent-request
  "The operator prompt, an IConsent `:guard-ask` request, for the agent's
   waiver request `req` (see `agent-request`). Pure."
  [{:keys [session-id rule ttl-ms reason]}]
  (let [rule-text (if (= :all rule) "all" (subs (str rule) 1))]
    {:kind    :guard-ask
     :tool    "a guard waiver"
     :call    (str "for session " session-id ": "
                   (if (= :all rule) "every waivable rule" (str "rule " rule-text))
                   " stops refusing for " (quot (long ttl-ms) 60000) " min")
     :rule-id rule-text
     :reason  reason}))

(m/=> consent-request [:=> [:cat [:map {:closed false}]] [:map {:closed false}]])

;;; ---------------------------------------------------------------------------
;;; The store (a plain map; the caller holds it)

(def empty-store {})

(defn grant
  "Ok with `store` plus the waiver `req` asks for, granted at `now`; or an err
   (see `validate-request`). A second grant for the same session and rule
   REPLACES the first, so re-granting is how a waiver is extended. Pure."
  [store req now]
  (let [v (validate-request req)]
    (if (r/ok? v)
      (let [req' (:ok v)
            w    (waiver req' now (:ttl-ms req'))]
        (r/ok (assoc store (store-key (:session-id req') (:rule req')) w)))
      v)))

(m/=> grant [:=> [:cat :map [:map {:closed false}] :int] :any])

(defn revoke
  "`store` without the waiver for `session-id` and `rule`. Pure."
  [store session-id rule]
  (dissoc store (store-key session-id rule)))

(m/=> revoke [:=> [:cat :map :string :keyword] :map])

(defn prune
  "`store` without its expired waivers. Pure."
  [store now]
  (into {} (filter (fn [[_ w]] (active? w now))) store))

(m/=> prune [:=> [:cat :map :int] :map])

(defn find-waiver
  "The ACTIVE waiver that covers `rule-id` for `session-id` at `now`, or nil.
   A waiver naming the rule wins over an `:all` one. An unwaivable rule, a
   nil rule or a nil session is never covered. Pure."
  [store session-id rule-id now]
  (when (and (some? session-id) (some? rule-id)
             (not (contains? unwaivable-rules rule-id)))
    (->> [(get store (store-key session-id rule-id))
          (get store (store-key session-id :all))]
         (filter #(active? % now))
         first)))

(m/=> find-waiver [:=> [:cat :map [:maybe :string] [:maybe :keyword] :int] [:maybe Waiver]])

;;; ---------------------------------------------------------------------------
;;; Evaluation

(defn waive
  "`decision` as the choke point should act on it, given `store`, the `event`
   it judged and `now`.

   A :deny that an active waiver covers becomes an :allow carrying
   `:guard/waived? true`, `:guard/would-verdict :deny` and `:guard/waiver`,
   with `:guard/enforcing?` left as the engine set it. Every other decision
   (an :ask, a :warn, an :allow, a :deny no waiver covers, an event with no
   `:session/id`) is returned unchanged. Pure."
  [store decision event now]
  (if (gd/denied? decision)
    (if-let [w (find-waiver store (:session/id event) (:guard/rule-id decision) now)]
      (assoc decision
             :guard/verdict :allow
             :guard/waived? true
             :guard/would-verdict :deny
             :guard/waiver w)
      decision)
    decision))

(m/=> waive [:=> [:cat :map Decision [:map {:closed false}] :int] Decision])

(defn request-call
  "The exact tool call an agent makes to ASK the operator for a waiver of
   `rule` for `session-id` over `minutes`: the `waiver` request verb on the
   visible route (guard.request-route), which a Claude Code session can
   load. Asking grants nothing: only the operator's yes does. Pure."
  [session-id rule minutes]
  (route/call "waiver"
              [[:session session-id]
               [:rule (if (= :all rule) "all" (subs (str rule) 1))]
               [:minutes minutes]
               [:reason "\"<one line: why this refusal is wrong here>\""]]))

(m/=> request-call [:=> [:cat :string :keyword [:or :int :string]] :string])

(defn with-grant-hint
  "A :deny `decision` whose reason also names the session id and the exact
   call that asks the operator to waive the rule for a while. Anything else,
   or a deny with no session id or no rule id, is returned unchanged. Pure."
  [decision event minutes]
  (let [sid  (:session/id event)
        rule (:guard/rule-id decision)]
    (if (and (gd/denied? decision) sid rule (not (contains? unwaivable-rules rule)))
      (update decision :guard/reason
              (fn [reason]
                (str reason
                     "\n\nIf this refusal is wrong for session " sid
                     ", ask the operator for a waiver: `" (request-call sid rule minutes)
                     "`. Only their yes grants it, and it expires.")))
      decision)))

(m/=> with-grant-hint [:=> [:cat Decision [:map {:closed false}] :int] Decision])
