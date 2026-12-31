;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.addon
  "GuardAddon — IAddon for the guard subsystem (addon-id \"hive.guard\").

   Holds the live `IGuard`, registers the `:mcp` projection, and exposes the
   seam a harness calls to have one moment judged. Sibling of hive.roles: the
   RoleCard grants tools, the guard enforces the grant.

   Lifecycle:
     initialize!       -> build the guard over the memory-axiom rule source,
                          register the :mcp projection.
     shutdown!         -> drop the guard, unregister :mcp.
     tools             -> [guard]: the seam over MCP (`hive-knowledge.guard.tool`),
                          for a harness outside this JVM. Fail-open. Its
                          REQUEST verbs (waiver, permission) are also
                          contributed to a visible root at initialize! and
                          retracted at shutdown! (guard.request-route), since
                          the `guard` root itself is hidden from tools/list.
     hooks             -> {:guard/decide decide} — the seam, reachable through
                          the host ext registry and dropped on shutdown.
     health            -> :ok only while a guard is live AND holds rules; a
                          guard holding zero rules reports :degraded, because
                          it is indistinguishable at the call site from a
                          permissive one.

   THE SEAM. `decide` never returns nil and never throws: a harness must not
   break because enforcement is absent or broken. It stamps every answer with
   `:guard/enforcing?`, and an answer carrying `false` is an ALLOW THAT NOBODY
   JUDGED — count those (see `status`) rather than reading them as permission.

   MODES. `:shadow` (the default) judges every call, RECORDS what it would have
   refused under `status`' `:shadowed`, and allows it. `:enforce` refuses.
   Shadow exists so a rule set can be measured against real sessions before it
   is given the power to interrupt one; `set-mode!` flips it live."
  (:require [hive-addon.protocol :as proto]
            [hive-knowledge.guard.ask :as ask]
            [hive-guard.core.engine :as engine]
            [hive-knowledge.guard.memory-source :as memory-source]
            [hive-knowledge.guard.projection.mcp :as mcp]
            [hive-guard.core.registry :as registry]
            [hive-spi.guard.decision :as gd]
            [hive-spi.guard.ports :as gp]
            [taoensso.timbre :as log]
            [hive-knowledge.guard.branch-lifecycle :as branch]
            [hive-knowledge.guard.tool :as guard-tool]
            [hive-guard.core.examples :as gx]
            [hive-knowledge.guard.agent-scope]
            [hive-knowledge.host.cloak :as consent]
            [hive-knowledge.guard.consent :as evidence]
            [hive-knowledge.guard.consent-ledger :as cledger]
            [hive-guard.core.ledger :as ledger]
            [hive-guard.core.runtime :as rt]
            [hive-knowledge.guard.build-output :as build-output]
            [hive-knowledge.guard.readiness :as readiness]
            [hive-knowledge.guard.waiver :as waiver]
            [hive-dsl.result :as r]
            [hive-knowledge.guard.pred.project-scope :as project-scope]
            [hive-knowledge.guard.memory-index :as memory-index]
            [hive-knowledge.guard.scope-enricher :as scope-enricher]
            [hive-addon.registry.commands :as addon-cmds]
            [hive-knowledge.guard.request-route :as route]
            [malli.core :as m]
            [hive-knowledge.guard.permission :as permission]))

;;; ===========================================================================
;;; Live guard (addon-managed)
;;; ===========================================================================

(defonce ^:private guard* (atom nil))

(defn append-gap-record "Bounded gap-record ring append. Lives in `hive-guard.core.runtime` now;
   kept here for callers." [& args] (apply rt/append-gap-record args))

(defn guard
  "The live IGuard, or nil when the addon is not initialized."
  []
  @guard*)

(defn armed?
  "True when a guard is live and holds at least one rule.

   Independent of `:mode`: an armed guard in :shadow still judges every call and
   records what it would have refused — it only declines to refuse."
  []
  (boolean (some-> @guard* gp/rules seq)))

(defn rule-count
  "How many rules the live guard is enforcing; 0 when none is live."
  []
  (count (or (some-> @guard* gp/rules) [])))

(defonce ^:private rt*
  ;; The open-core runtime (hive-guard.core.runtime): mode, unjudged-allow
  ;; counter, shadow counter and durable ledger. Replaced at initialize!.
  ;; Before the first initialize! it is a shadow runtime with NO ledger, so a
  ;; `decide` reaching an unmounted guard is still counted as a gap.
  (atom (rt/make-runtime {:ledger-path false})))

(def ^:dynamic *default-ledger-path*
  "Where the durable ledger goes when no `:ledger-path` is configured.

   DYNAMIC because it is the isolation seam. The addon is constructed at nine
   call sites in the test tree alone, and a default that writes to the user's
   real ledger would need every one of them to remember to opt out. One of them
   forgot, and test rule-ids landed in the production count before anyone
   noticed. A namespace fixture rebinds this once and covers every test in the
   namespace, including the ones nobody has written yet.

   Read at CALL time by `open-ledger!`, so a binding actually takes."
  (str (System/getProperty "user.home") "/.config/hive-mcp/guard-ledger.ednl"))

(defn- open-runtime!
  "Replace the runtime with one built from `config` (legacy or plain shape,
   see hive-guard.core.mode), draining the previous runtime's ledger.

   The ledger: `:ledger-path` false disables it, a string names the file, and
   ABSENT takes `*default-ledger-path*` (hive's path, not the core's) rather
   than disabling. Absent has to work: the programmatic mount hands this addon
   an empty config. Throws only for an unknown mode."
  [config]
  (let [new-rt (rt/make-runtime config {:default-ledger-path *default-ledger-path*})
        old-rt @rt*]
    (reset! rt* new-rt)
    (rt/close! old-rt)
    new-rt))

(defn mode
  "The enforcement mode: :enforce or :shadow."
  []
  (rt/mode @rt*))

(defn set-mode!
  "Set the enforcement mode. :shadow records what WOULD have been denied and
   allows it; :enforce refuses. Returns the new mode.
   Throws on any other value — a mode nobody recognises must not silently
   become the permissive one."
  [m]
  (rt/set-mode! @rt* m))

(defn ledger-entry
  "The durable ledger entry for refusing `event` with `decision`. Pure.
   Delegates to `hive-guard.core.ledger/ledger-entry`; kept for callers."
  [decision event shadow?]
  (ledger/ledger-entry decision event shadow?))

(defonce ^:private readiness*
  ;; kind -> (fn [arg opts] -> {:ready? bool :install str} | nil). The OPEN
  ;; registry `:rule/requires` is checked against; see guard.readiness.
  (atom readiness/default-checkers))

(defn register-readiness!
  "Register `checker`, (fn [arg opts] -> {:ready? bool :install string} | nil),
   for requirement kind `kind` (a `:rule/requires` entry `[kind arg opts?]`).
   nil means the checker cannot say, which leaves a deny standing. Returns kind."
  [kind checker]
  (swap! readiness* assoc kind checker)
  kind)

(defn unregister-readiness!
  "Remove the checker for `kind`. A requirement of that kind is then unchecked
   and leaves its deny standing. Returns kind."
  [kind]
  (swap! readiness* dissoc kind)
  kind)

(defn readiness-kinds
  "The requirement kinds a checker is registered for."
  []
  (set (keys @readiness*)))

(defn- soften-unready
  "`decision` with every deny whose prescribed alternative is not ready
   softened to a warn that asks for the install (guard.readiness). Total: a
   failure here leaves the decision as the engine made it."
  [decision event]
  (if (not= :deny (:guard/verdict decision))
    decision
    (try
      (readiness/soften-unready (or (some-> @guard* gp/rules) [])
                                @readiness* decision event engine/decide)
      (catch Exception e
        (log/warn e "guard: readiness check failed; the decision stands")
        decision))))

(defonce ^:private ask-opts*
  ;; opts for `ask/resolve-ask` minus :now: :native-askers, :consent, :ttl-ms.
  (atom {:native-askers ask/default-native-askers
         :consent       (consent/deny-consent)
         :ttl-ms        ask/default-grant-ttl-ms}))

(defonce ^:private consent-asks*
  ;; The last consent asks (guard.consent-ledger rows), granted and refused,
  ;; this JVM. Reset at initialize!.
  (atom []))

(defn consent-asks
  "The last operator asks the guard made (waiver, permission, floor :ask),
   granted and refused, oldest first: guard.consent-ledger rows."
  []
  @consent-asks*)

(m/=> consent-asks [:=> [:cat] [:vector cledger/Row]])

(defn- consent-ledger-path
  "Where `config` puts the consent ledger: beside the guard ledger
   (guard.consent-ledger/path-for). `:ledger-path` false keeps it in memory
   only; absent takes `*default-ledger-path*`, read now, so a test's binding
   takes."
  [config]
  (let [p (:ledger-path config)]
    (cond
      (false? p)  nil
      (string? p) (cledger/path-for p)
      (nil? p)    (cledger/path-for *default-ledger-path*)
      :else       nil)))

(defn- ask-opts-for
  "The `ask-opts*` value `config` asks for. `:ask` may carry :native-askers
   (set of harness ids), :ttl-ms, and :channel (\"notify\", \"emacs\", or
   anything else to refuse every non-native ask) or :consent (an IConsent,
   which wins over :channel). Default channel: notify. :on-native-ask is the
   port a native prompt is announced through (`ask/resolve-ask`); default
   the hivemind shout, false for none."
  [config]
  (let [{:keys [native-askers ttl-ms channel on-native-ask] :as a} (:ask config)]
    {:record        (cledger/recorder consent-asks* (consent-ledger-path config))
     ;; Who says a consent port's :approved-via is a human surface: the
     ;; hive-notify registry, read at decision time. A test injects a stub.
     :surface-of    (or (:surface-of a) evidence/registry-surface)
     :native-askers (or native-askers ask/default-native-askers)
     :ttl-ms        (or ttl-ms ask/default-grant-ttl-ms)
     :consent       (or (:consent a) (evidence/asker-for (or channel "notify")))
     :on-native-ask (if (contains? a :on-native-ask) (or on-native-ask nil) ask/shout-to-hivemind)}))

(defn- gap!
  "Record that one event went unjudged for `reason`, and answer with an allow
   that says so."
  ([reason detail] (gap! reason detail nil nil))
  ([reason detail rule-id tool]
   (rt/gap! @rt* reason detail rule-id tool)))

(def fail-closed-decision
  "The GuardDecision the seam answers when the GUARD ITSELF failed: a Throwable
   or a timeout while judging.

   FAIL CLOSED. Until 2026-12-16 the seam re-threw a Throwable here, the bb
   dispatcher caught it and printed `{}`, and every harness reads `{}` as \"no
   decision\" and runs the call unjudged: a guard that fell over allowed the very
   call it exists to judge.

   ONE constant built from literals: no rule, no predicate, no projection, no
   clock, no logger. Nothing on the error path runs a function that can throw
   again, so an answer exists even when the JVM has no heap left to build one.
   `:guard/fail-closed?` keeps :shadow from downgrading it (hive-guard.core.mode)."
  {:guard/verdict      :deny
   :guard/phase        :pre-tool
   :guard/rule-id      :guard/error
   :guard/reason       "guard error, refused \u2014 the guard failed while judging this call, so the call was not allowed."
   :guard/citations    [:guard/error]
   :guard/enforcing?   true
   :guard/fail-closed? true})

(def fail-closed-raw
  "The refusal in EVERY harness's own shape, for when the projection is absent
   or is itself what threw. A dispatcher prints `select-keys` of it, so each
   vendor receives only the keys it reads and every one of them says refuse."
  {:hookSpecificOutput
   {:hookEventName      "PreToolUse"
    :permissionDecision "deny"
    :permissionDecisionReason
    "REFUSED by the hive guard.\n\nguard error, refused \u2014 the guard failed while judging this call, so the call was not allowed.\nRule: :guard/error"}
   :decision     "block"
   :reason       "REFUSED by the hive guard.\n\nguard error, refused \u2014 the guard failed while judging this call, so the call was not allowed.\nRule: :guard/error"
   :status       "deny"
   :notice       "REFUSED by the hive guard.\n\nguard error, refused \u2014 the guard failed while judging this call, so the call was not allowed.\nRule: :guard/error"
   :kimi/exit    2
   :kimi/message "REFUSED by the hive guard.\n\nguard error, refused \u2014 the guard failed while judging this call, so the call was not allowed.\nRule: :guard/error"})

(defn fail-closed-answer
  "The harness's REFUSAL for `harness`: `fail-closed-decision` encoded by that
   harness's own projection (so the wire shape is the projection's, never a
   second encoder), merged with `fail-closed-raw` when the projection is absent
   or is itself what threw. TOTAL: never throws."
  [harness]
  (try
    (let [p (try (registry/projection harness) (catch Throwable _ nil))]
      (if p
        (merge fail-closed-decision
               (try (into {} (gp/encode-decision p fail-closed-decision))
                    (catch Throwable _ fail-closed-raw)))
        (merge fail-closed-decision fail-closed-raw)))
    (catch Throwable _ fail-closed-raw)))

(m/=> fail-closed-answer [:=> [:cat :any] :map])

(def default-refresh-policy
  "When the seam re-reads the rule sources. Policy DATA: `initialize!` merges
   the config's `:refresh` map over it.

     :cooldown-ms  minimum gap between two seam attempts, whatever the reason;
                   also the CEILING of the arming backoff.
     :backoff-base-ms  while a guard is still ARMING (it holds no rules, or has
                   never re-read its sources) each failed attempt doubles the
                   wait: base * 2^(failures-1), capped at :cooldown-ms
                   (2s, 4s, 8s ... 60s). A source that timed out under load is
                   retried in seconds, not after a minute. nil = the plain
                   cooldown.
     :interval-ms  a guard that HOLDS rules re-reads once its last successful
                   refresh is older than this, so a rule written by a path
                   that skipped the write hook still arms, just later."
  {:cooldown-ms     60000
   :backoff-base-ms 2000
   :interval-ms     300000})

(defn- system-clock [] (System/currentTimeMillis))

(defonce ^:private clock*
  ;; (fn [] epoch-ms). A port, injected through `initialize!`'s `:clock`, so
  ;; the periodic path is testable by moving a clock rather than sleeping.
  (atom system-clock))

(defonce ^:private policy* (atom default-refresh-policy))

(defn- now-ms [] (long (@clock*)))

(defn- asked-projects
  "`ask/resolve-ask`'s :projects-of: the project ids `event` reaches outside
   its session, judged under the match spec of the live rule that asked
   (so its :match/allow-projects still counts), or nil."
  [decision event]
  (let [rule (some #(when (= (:rule/id %) (:guard/rule-id decision)) %)
                   (or (some-> @guard* gp/rules) []))]
    (project-scope/violation-projects event (or (:rule/match rule) {})
                                      (project-scope/filesystem-fx))))

(defonce ^:private waivers*
  ;; The waiver store (guard.waiver): {[session-id rule|:all] waiver}, and the
  ;; count of denies each rule had waived. Written only by `grant-waiver!`
  ;; (the operator's yes, through `request-waiver!`); reset at initialize!.
  (atom {:store {} :waived {}}))

(def waiver-hint-minutes
  "The duration a deny reason's grant hint proposes."
  15)

(defn- apply-waiver
  "`decision` with every deny an active waiver covers lifted
   (guard.waiver/waive) and counted under `status`' `:waivers :waived`.

   The engine's fold reports ONE rule, so lifting it could hide a second deny
   no waiver covers. Each waived rule is therefore removed and the event
   folded again over the rest (softened by readiness, as the first fold
   was), until the answer is not a waivable deny. A remaining deny refuses,
   with the hint naming the session and the grant; a remaining warn or ask
   stands; otherwise the first waived allow is the answer.
   Total: a failure leaves the decision as it came in."
  [decision event]
  (if (not= :deny (:guard/verdict decision))
    decision
    (try
      (let [now (now-ms)
            store (:store @waivers*)]
        (loop [rules  (vec (or (some-> @guard* gp/rules) []))
               d      decision
               waived []]
          (let [w (when (= :deny (:guard/verdict d)) (waiver/waive store d event now))]
            (if (:guard/waived? w)
              (let [others (vec (remove #(= (:rule/id %) (:guard/rule-id w)) rules))]
                (recur others
                       (soften-unready (merge (engine/decide others event)
                                              (select-keys d [:guard/enforcing?]))
                                       event)
                       (conj waived w)))
              (cond
                (empty? waived)
                (waiver/with-grant-hint d event waiver-hint-minutes)

                (= :deny (:guard/verdict d))
                (waiver/with-grant-hint d event waiver-hint-minutes)

                :else
                (do (swap! waivers* update :waived
                           (fn [m] (reduce #(update %1 (:guard/rule-id %2) (fnil inc 0)) m waived)))
                    (log/info "guard: a deny was waived" {:rules   (mapv :guard/rule-id waived)
                                                           :session (:session/id event)})
                    (if (contains? #{:warn :ask} (:guard/verdict d))
                      (assoc d :guard/waived (mapv :guard/waiver waived))
                      (first waived))))))))
      (catch Exception e
        (log/warn e "guard: waiver check failed; the decision stands")
        decision))))

(defn- grant-waiver!
  "Install a waiver the operator granted: `req` is guard.waiver's request
   ({:session-id :rule :ttl-ms :granted-by}). Anything not granted by :human
   is refused (:guard/waiver-self-grant). Result<waiver>. PRIVATE: the only
   caller is `request-waiver!`, after the operator's yes."
  [req]
  (let [now (now-ms)
        res (waiver/grant (:store @waivers*) req now)]
    (if (r/ok? res)
      (let [store (waiver/prune (:ok res) now)]
        (swap! waivers* assoc :store store)
        (r/ok (get store [(:session-id req) (:rule req)])))
      res)))

(defn revoke-waiver!
  "Drop the waiver for `session-id` and `rule` (a rule id or :all). Revoking
   only narrows what is allowed, so an agent may call it. Returns nil."
  [session-id rule]
  (swap! waivers* update :store waiver/revoke session-id rule)
  nil)

(defn waivers
  "The ACTIVE waivers, as a vector of waiver values."
  []
  (vec (vals (waiver/prune (:store @waivers*) (now-ms)))))

(defn request-waiver!
  "An AGENT asks for a waiver: `params` {:session :rule :minutes :reason}.
   The request is shape-checked (guard.waiver/agent-request; one naming who
   grants it is refused as a self-grant, minutes are capped), then put to the
   OPERATOR through the configured IConsent channel as a `:guard-ask`. Only
   an explicit yes with `consent/Evidence` naming the backend that answered
   (a consent port's `{:ok :granted :approved-via <backend>}`, see
   guard.consent/port-answer) installs it; the waiver stores that backend as
   `:waiver/approved-via`. Result<waiver>; anything else (a no, no answer, a
   timeout, no channel, a throw, `:granted` without `:approved-via`, any
   other ok value) is :guard/waiver-refused and installs nothing. Every ask,
   granted or refused, is one row of the consent ledger (`consent-asks`).
   Never throws."
  [params]
  (try
    (let [req (waiver/agent-request params)]
      (if-not (r/ok? req)
        req
        (let [{:keys [consent record surface-of]} @ask-opts*
              w      (:ok req)
              answer (cledger/ask! record consent (waiver/consent-request w)
                                   {:kind     :waiver
                                    :asked-by (:session-id w)
                                    :asked-by-source :claimed
                                    :session  (:session-id w)
                                    :rule     (:rule w)
                                    :minutes  (quot (long (:ttl-ms w)) 60000)
                                    :reason   (:reason w)}
                                   surface-of)]
          (if (and (r/ok? answer) (evidence/approved-via (:ok answer)))
            (grant-waiver! (-> (:ok req) (dissoc :reason) (assoc :consent (:ok answer))))
            (r/err :guard/waiver-refused
                   {:reason  (:reason answer)
                    :message (str "the operator did not grant the waiver: "
                                  (or (:message answer) "no answer"))})))))
    (catch Throwable e
      (r/err :guard/waiver-refused
             {:reason  :channel-failed
              :message (str "the consent channel failed: " (ex-message e))}))))

(defn- apply-mode
  "Soften a deny whose alternative is not installed, lift a deny an active
   human-granted waiver covers, then record a refusal or an ask, and in
   :shadow DOWNGRADE it to an allow that says so. Both modes record; a waived
   call is not a refusal and is counted under `status`' `:waivers` instead.
   The mode logic is the core's (`rt/apply-mode!`)."
  [decision event]
  (rt/apply-mode! @rt* (apply-waiver (soften-unready decision event) event) event))

(defn retry-wait-ms
  "How long the seam waits after an attempt before the next. Pure. The plain
   `:cooldown-ms` while nothing has failed (`:failures` 0 or nil) or no
   `:backoff-base-ms` is set; otherwise the base doubled per consecutive
   failure, capped at `:cooldown-ms`."
  [{:keys [cooldown-ms backoff-base-ms failures]}]
  (let [n (long (or failures 0))]
    (if (and backoff-base-ms (pos? n))
      (min (long cooldown-ms)
           (* (long backoff-base-ms) (bit-shift-left 1 (min 20 (dec n)))))
      (long cooldown-ms))))

(m/=> retry-wait-ms [:=> [:cat :map] :int])

(defn refresh-due?
  "Should the seam re-read the rule sources now? Pure.

     :rule-count    rules the live guard holds
     :last-ms       when the seam last ATTEMPTED a reload; nil or 0 = never
     :refreshed-ms  when the sources were last re-read SUCCESSFULLY, by any
                    path (init, the seam, `refresh!`, a guard-rule write);
                    nil or 0 = never
     :failures      consecutive attempts that did not re-read the sources
     :now           epoch ms
     :cooldown-ms / :backoff-base-ms / :interval-ms  see `default-refresh-policy`

   A guard is ARMING while it holds no rules (a source cold at init) or has
   never re-read its sources (it runs on a carried-over snapshot). Due when
   the wait since the last attempt has passed (or there was no attempt) AND
   either the guard is arming or its last successful refresh is older than the
   interval (a rule written since then is not loaded). The wait backs off with
   `:failures` while arming (`retry-wait-ms`); an armed guard's periodic
   refresh waits the plain cooldown."
  [{:keys [rule-count last-ms refreshed-ms now interval-ms] :as args}]
  (let [never?  #(or (nil? %) (zero? (long %)))
        since   #(- (long now) (long %))
        arming? (or (zero? (long rule-count)) (never? refreshed-ms))
        wait    (retry-wait-ms (cond-> args (not arming?) (dissoc :failures)))]
    (boolean
     (and (or (never? last-ms) (> (since last-ms) wait))
          (or arming? (> (since refreshed-ms) (long interval-ms)))))))

(defonce ^:private rearm*
  ;; The seam's reload window for ONE guard instance. `initialize!` resets it
  ;; with the new guard, so a re-initialized addon starts a fresh window.
  (atom {:guard nil :attempts 0 :failures 0 :last-ms 0 :refreshed-ms 0}))

(defonce ^:private snapshot*
  ;; The last NON-EMPTY rule set a live guard held, with the source ids that
  ;; produced it: {:source-ids [kw] :rules [rule]}. The re-init path
  ;; (shutdown!/initialize!, a remount after `git live`) builds a NEW guard,
  ;; and a source that is slow or down at that moment would leave it holding
  ;; nothing. A new guard over the same sources starts from this instead, so a
  ;; failed first read keeps the previous rules (the engine refuses to replace
  ;; a non-empty set with a failed or empty load).
  (atom nil))

(defn- window-of
  "The reload window `r` records for guard `g`, or a fresh one when `r`
   belongs to another guard. Pure."
  [r g]
  (if (identical? g (:guard r))
    r
    {:guard g :attempts 0 :failures 0 :last-ms 0 :refreshed-ms 0}))

(defn- live-guard!
  "The live guard, re-seated on the current `DefaultGuard` class when an engine
   reload left it on an old one (see `engine/reseat`). The re-seated guard is
   published to `guard*` under CAS and the reload window follows it, so the
   re-arm counters survive. nil when no guard is live."
  []
  (let [g  @guard*
        g' (engine/reseat g)]
    (when (and (not (identical? g g')) (compare-and-set! guard* g g'))
      (swap! rearm* (fn [r] (if (identical? g (:guard r)) (assoc r :guard g') r)))
      (log/info "guard: re-seated a guard built before the engine reload"))
    @guard*))

(defn- claim-refresh!
  "True for exactly ONE caller when `refresh-due?` holds for the live guard
   `g` at `now`; false for every other caller. The claim stamps the attempt
   under CAS, so a burst of concurrent calls pays one reload."
  [g now]
  (let [prev @rearm*
        w    (window-of prev g)]
    (and (refresh-due? (merge @policy* w {:rule-count (rule-count) :now now}))
         (compare-and-set! rearm* prev
                           (assoc w
                                  :attempts (inc (long (:attempts w)))
                                  :last-ms  now)))))

(defn- refreshed?
  "True when an engine refresh report says the sources were actually re-read,
   rather than the previous rule set kept because every source failed."
  [report]
  (and (map? report) (not (:kept-previous? report))))

(defn- source-ids
  "The ids of `g`'s rule sources (those that can name themselves)."
  [g]
  (vec (keep #(try (gp/source-id %) (catch Exception _ nil))
             (some-> g :sources))))

(defn- remember-snapshot!
  "Keep `g`'s rules as the snapshot the next guard over the same sources starts
   from, when it holds any. An empty guard never overwrites a good snapshot."
  [g]
  (when-let [rules (seq (some-> g gp/rules))]
    (reset! snapshot* {:source-ids (source-ids g) :rules (vec rules)})))

(defn- mark-refreshed!
  "Record that `g`'s sources were re-read successfully at `now`: the backoff
   restarts, the rules become the carry-over snapshot, and a guard that now
   holds rules is no longer disarmed."
  [g now]
  (remember-snapshot! g)
  (swap! rearm* (fn [r] (cond-> (assoc (window-of r g) :refreshed-ms now :failures 0)
                          (seq (gp/rules g)) (dissoc :disarmed-since)))))

(defn- mark-failed!
  "Record one more consecutive attempt on `g` that did not re-read its sources
   (a source threw or timed out, or the load was refused); the next attempt
   waits longer (`retry-wait-ms`)."
  [g]
  (swap! rearm* (fn [r] (update (window-of r g) :failures (fnil inc 0)))))

(defn- rearm-state
  "The re-arm counters for the guard that is live NOW. Zeros when the recorded
   window belongs to a guard that has since been replaced — a count carried
   over from a dead guard says nothing about this one. `:disarmed-since` (epoch
   ms) is present only while the guard holds no rules."
  []
  (let [r @rearm*]
    (if (and @guard* (identical? (:guard r) @guard*))
      (cond-> (select-keys r [:attempts :failures :last-ms :refreshed-ms])
        (and (not (armed?)) (:disarmed-since r)) (assoc :disarmed-since (:disarmed-since r)))
      {:attempts 0 :failures 0 :last-ms 0 :refreshed-ms 0})))

(defn- carry-over!
  "Seed the rule-less guard `g` with the previous snapshot when it was taken
   over the same sources. True when it was seeded. The seeded rules were
   admitted by the previous guard; the seam's next refresh re-admits them
   against the current engine and predicate table. Never throws."
  [g]
  (let [{:keys [rules] :as snap} @snapshot*
        a                        (some-> g :rules-atom)]
    (boolean
     (when (and (seq rules)
                (instance? clojure.lang.IAtom a)
                (empty? @a)
                (= (:source-ids snap) (source-ids g)))
       (reset! a rules)
       true))))

(defn- seat-window!
  "Open the reload window for the freshly built guard `g` at `now`, and settle
   what it starts from:
     rules loaded at build  -> just refreshed; they become the snapshot.
     none, a snapshot of the same sources exists -> seeded from it. The window
       stays un-refreshed, so the seam keeps retrying (with backoff) until a
       real read succeeds.
     none and no snapshot   -> disarmed since `now`."
  [g now]
  (let [loaded?  (pos? (long (count (or (some-> g gp/rules) []))))
        carried? (and (not loaded?) (carry-over! g))]
    (when loaded? (remember-snapshot! g))
    (when carried?
      (log/warn "guard: the rule source gave nothing at init; starting from the previous rule snapshot"
                {:rules (rule-count)}))
    (reset! rearm* (cond-> (window-of nil g)
                     loaded?                     (assoc :refreshed-ms now)
                     (not (or loaded? carried?)) (assoc :disarmed-since now)))))

(defn- disarmed-enforcing?
  "True when the live guard holds no rules while the mode is :enforce."
  []
  (and (not (armed?)) (= :enforce (mode))))

(defn clear-snapshot!
  "Forget the carried-over rule snapshot, so the next initialize! trusts only
   what its sources answer. For tests and operators; returns nil."
  []
  (reset! snapshot* nil)
  nil)

(m/=> clear-snapshot! [:=> [:cat] :nil])

(defn- ensure-armed!
  "Re-read every rule source when `refresh-due?` says so: the live guard holds
   NO rules, or its last successful refresh is older than the policy's
   `:interval-ms`. At most one attempt per `:cooldown-ms` per guard instance.

   Total: never throws. A failed attempt leaves the current rule set standing
   and is counted under `status`' `:rearm`."
  []
  (when-let [g (live-guard!)]
    (let [now  (now-ms)
          was0 (zero? (rule-count))]
      (when (claim-refresh! g now)
        (try
          (let [{:keys [loaded] :as report} (gp/refresh! g)
                report (assoc report :attempt (:attempts @rearm*))]
            (if (refreshed? report) (mark-refreshed! g now) (mark-failed! g))
            (cond
              (not was0)
              (log/info "guard: periodic refresh — the rule set was older than the interval" report)

              (pos? (long (or loaded 0)))
              (log/info "guard: armed on retry — the rule source was cold at init" report)

              :else
              (log/warn "guard: re-arm attempt loaded no rules" report)))
          (catch Exception e
            (mark-failed! g)
            (log/warn e "guard: re-arm attempt failed"
                      {:attempt (:attempts @rearm*)})))))))

(defonce ^:private ports* (atom {}))

(defonce ^:private adopt* (atom {:swept {} :sweeps 0 :adopted []}))

(defn projection-snapshot-changed?
  "True when published projection keys or the identity of any resolved value
   changed. Equality is insufficient: a remount can publish an equal but fresh
   projection whose decoding behavior depends on its closure. Pure."
  [previous current]
  (or (not= (set (keys previous)) (set (keys current)))
      (boolean (some (fn [[k v]] (not (identical? v (get previous k)))) current))))

(defn- adopt-one!
  "Register the projection hook key `k` names, answering its harness-id, or nil
   when `k` names no usable projection.

   Total: never throws. A value that is not an `IGuardProjection` is logged and
   skipped rather than registered — a registry entry that cannot decode is
   worse than an absent one, because `decide` would stop reporting the gap.
   A key whose harness disagrees with the projection's own `harness-id` is
   registered under the PROJECTION's, which is the single source for it."
  [get-ext k]
  (try
    (let [v (get-ext k)
          v (if (var? v) @v v)]
      (cond
        (nil? v) nil

        (not (satisfies? gp/IGuardProjection v))
        (do (log/warn "guard: ignoring a projection key whose value is not an IGuardProjection"
                      {:key k :type (some-> v class .getName)})
            nil)

        :else
        (let [id (registry/register! v)]
          (when (not= id (gp/harness-of k))
            (log/warn "guard: a vendor published its projection under a key naming another harness"
                      {:key k :registered-as id}))
          id)))
    (catch Exception e
      (log/warn e "guard: could not adopt a published projection" {:key k})
      nil)))

(defn- adopt-projections!
  "Adopt every `IGuardProjection` a vendor addon published under
   `gp/projection-ext-ns` in the host extension registry.

   Returns the vector of harness-ids adopted by THIS sweep, possibly empty.
   Total: never throws. Answers [] when the host injected no `:extension/keys`
   port, so a host that cannot enumerate its registry degrades to the
   projections this addon registered itself. Records `:ports?` either way, so
   an empty result says WHICH of the two happened.

   Gated on published keys and resolved value identities, not on a clock:
   listing and resolving the handful of projection keys are map reads. A stable
   snapshot avoids re-registration; a remount under the SAME key is adopted on
   the next decision. A time window would leave a late mount unjudged until
   it expired.

   PULL, not push: a vendor publishes its projection as an inert hook and the
   guard reads it here, so neither has to mount before the other."
  []
  (let [{list-keys :extension/keys get-ext :extension/get} @ports*
        ports? (boolean (and (ifn? list-keys) (ifn? get-ext)))]
    (swap! adopt* assoc :ports? ports?)
    (if-not ports?
      []
      (try
        (let [snapshot (into {} (map (fn [k] [k (let [v (get-ext k)] (if (var? v) @v v))]))
                             (filter gp/projection-ext-key? (list-keys)))]
          (if-not (projection-snapshot-changed? (:swept @adopt*) snapshot)
            []
            (let [adopted (into [] (keep (fn [[k v]] (adopt-one! (constantly v) k))) snapshot)]
              (swap! adopt* (fn [s]
                              (-> s
                                  (assoc :swept snapshot)
                                  (update :sweeps (fnil inc 0))
                                  (update :adopted #(vec (distinct (concat % adopted)))))))
              (when (seq adopted)
                (log/info "guard: adopted vendor projections" {:harnesses adopted}))
              adopted)))
        (catch Exception e
          (log/warn e "guard: projection sweep failed")
          [])))))

(defn request-permission!
  "Request project access for a session or a number of minutes. Only the
   configured operator consent channel can approve."
  [params]
  (ask/request-permission! params {:consent (:consent @ask-opts*) :clock now-ms
                                   :record  (:record @ask-opts*)
                                   :surface-of (:surface-of @ask-opts*)}))

(m/=> request-permission! [:=> [:cat :map] permission/PermissionResult])

(defn permissions
  "Active operator-granted project permissions."
  []
  (ask/permissions (now-ms)))

(m/=> permissions [:=> [:cat] [:vector permission/Permission]])

(defn revoke-permission!
  "Revoke one permission. Revocation only narrows access."
  [session project]
  (ask/revoke-permission! session project))

(m/=> revoke-permission! [:=> [:cat :string :string] :nil])

(defn status
  "Introspection for the guard seam.

   {:mode :enforce|:shadow
    :armed? bool :rules int :sources [keyword] :harnesses [keyword]
    :gaps {reason count} :gap-records [{:kind reason :rule-id keyword
                                       :ex-message string :tool string :at epoch-ms}]
    :ledger-path string|nil :shadowed {rule-id count}
    :counting-since epoch-ms|nil
    :ledger {:by-rule {rule-id count} :denied int :shadowed int :unjudged int
             :dropped int :unreadable int :since epoch-ms|nil}
    :rearm {:attempts int :failures int :last-ms long :refreshed-ms long
            :disarmed-since epoch-ms}   ; :disarmed-since only while no rules
    :waivers {:active int :waived {rule-id count}}
    :adopted {:harnesses [keyword] :sweeps int :ports? bool}}

   A non-empty `:gaps` means events reached the seam and were allowed WITHOUT
   being judged. It is the only signal that distinguishes a live guard from a
   disarmed one at the call site. `:gap-records` retains the last 128 diagnostic
   contexts, oldest first, for THIS JVM only.

   `:shadowed` is what :enforce WOULD have refused, THIS RUN.

   `:counting-since` is when this JVM's ledger began. `:gaps`, `:shadowed` and
   `:adopted` all live in memory and start empty at `initialize!`, so a zero
   count means \"none since that instant\", never \"none ever\": read the window
   before reading the counts. A long-running guard with an empty `:shadowed`
   is evidence; a freshly restarted one is not.

   `:ledger` is the DURABLE record and carries its own `:since`, which spans
   every run that wrote to the file. It counts refusals in both modes, so it
   keeps accumulating after the flip to :enforce, where `:shadowed` stops. Its
   `:unjudged` counts fail-open records appended externally at `:ledger-path`.
   Its `:dropped` is refusals the bounded queue shed under load, and `:unreadable`
   is lines a kill during an append left truncated: both are non-zero only when
   the count understates the truth, so read them before trusting a total.

   `:rearm` counts the reloads the seam attempted because the guard held no
   rules or its rule set was older than the refresh interval; a non-zero
   `:attempts` beside `:rules 0` means the source is still cold.
   `:refreshed-ms` is the last SUCCESSFUL re-read, from any path. `:failures`
   counts the consecutive attempts that did not re-read the sources; it drives
   the backoff and resets on a success. A guard re-initialized over the same
   sources starts from the previous rule snapshot (see `snapshot*`), so a
   source that is slow at that moment leaves it armed on the old rules, with
   `:refreshed-ms` 0 until a real read succeeds. `:disarmed-since` is when a
   guard that holds NO rules (and has no snapshot to start from) came up; in
   :enforce its events are announced gaps (`:gaps` `:disarmed`), not judged
   allows.

   `:waivers` is how many operator-granted waivers are active now and, per
   rule, how many denies a waiver lifted this run. A waived call is judged
   (`:guard/enforcing? true`) but is not a refusal, so it is not in `:ledger`.

   `:adopted` names the harnesses picked up from vendor-published hooks, and
   how many sweeps ran. A `:no-projection` gap for a harness that IS listed in
   `:harnesses` is a decode failure; one for a harness that is not is a vendor
   addon that never published.

   `:ports?` false means the host never injected `:extension/keys`, so no sweep
   could run: read it before concluding that no vendor published."
  []
  ;; :mode :gaps :shadowed :counting-since :ledger come from the core runtime.
  (merge
   (rt/status @rt*)
   {:armed?    (armed?)
    :rules     (rule-count)
    :sources   (vec (keep #(try (gp/source-id %) (catch Exception _ nil))
                          (some-> @guard* :sources)))
    :harnesses (registry/harnesses)
    :rearm     (rearm-state)
    :permissions {:active (count (permissions))}
    :waivers   {:active (count (waivers))
                :waived (:waived @waivers*)}
    :adopted   {:harnesses (:adopted @adopt*)
                :sweeps    (:sweeps @adopt*)
                :ports?    (boolean (:ports? @adopt*))}}))

;;; ===========================================================================
;;; Enrichers — effects gathered BEFORE a pure evaluation
;;; ===========================================================================

(defonce ^:private enrichers*
  ;; k -> (fn [event] -> event). The branch-lifecycle, build-output,
  ;; memory-index and scope enrichers are registered by default (build-output
  ;; only attaches facts at :stop and arms nothing until a rule reads them;
  ;; memory-index only names the offending MEMORY.md lines; scope resolves the
  ;; :project/ids and :agent/kind that scoped rules read); a host or addon
  ;; adds its own with `register-enricher!`.
  (atom {::branch-lifecycle #'branch/enrich
         ::build-output     #'build-output/enrich
         ::memory-index     #'memory-index/enrich
         ::scope            #'scope-enricher/enrich}))

(defn register-enricher!
  "Register `f`, (fn [event] -> event), under `k`. It runs on every decoded
   event before evaluation, so it may attach facts that only an effect can
   gather (git state, a clock) for a PURE `:match/pred` to read. Returns k."
  [k f]
  (swap! enrichers* assoc k f)
  k)

(defn unregister-enricher!
  "Remove the enricher registered under `k`. Returns k."
  [k]
  (swap! enrichers* dissoc k)
  k)

(defn- enrich
  "Thread `event` through every enricher. Total: an enricher that throws or
   answers a non-map is skipped and logged, and the event is judged as it was."
  [event]
  (reduce (fn [e [k f]]
            (try
              (let [e' (f e)]
                (if (map? e') e' e))
              (catch Exception ex
                (log/warn ex "guard: enricher failed; skipped" {:enricher k})
                e)))
          event
          @enrichers*))

(defn evaluate-event
  "Judge an already-decoded GuardEvent against the live guard.

   Returns a GuardDecision, ALWAYS. An event no rule matches folds to a bare
   `:allow` stamped `:guard/enforcing? true`; an absent or throwing guard folds
   to an allow stamped `:guard/enforcing? false` and is counted in `status`."
  [event]
  (let [g (live-guard!)]
    (if (and g (disarmed-enforcing?))
      ;; No rules in :enforce is not "nothing matched": nobody judged this
      ;; event. Say so (a counted, stamped gap, degraded health) instead of
      ;; folding an empty rule set to an `:allow` stamped as judged.
      (gap! :disarmed "the live guard holds no rules" nil (:tool/name event))
      (rt/evaluate @rt* g event))))

(defonce ^:private metrics-record
  ^{:doc "Deref: `hive-ttracking.metrics/record!` or nil when that namespace is
          absent. Required once; later derefs re-check with a plain `resolve`,
          so a port mounted after first use is still picked up."}
  (let [d (delay (try (requiring-resolve 'hive-ttracking.metrics/record!)
                      (catch Throwable _ nil)))]
    (reify clojure.lang.IDeref
      (deref [_] (or @d (resolve 'hive-ttracking.metrics/record!))))))

(defn decide-label
  "The bounded metrics label for a decoded guard `event`: its tool name for a
   tool phase (cut to 64 chars), else the phase name, else \"-\". Pure."
  [event]
  (let [t (when (map? event) (:tool/name event))]
    (cond
      (and (string? t) (not= "" t)) (if (> (count t) 64) (subs t 0 64) t)
      (keyword? (:guard/phase event)) (name (:guard/phase event))
      :else "-")))

(defn record-decide!
  "Record one `decide` that started at `start-ns` (System/nanoTime) as
   `[:guard/decide label]`; outcome :error for a gap (an unjudged allow) or a
   throw. Total: never throws, no-op without the port."
  [label start-ns outcome]
  (when-let [f @metrics-record]
    (try (f [:guard/decide label] (- (System/nanoTime) (long start-ns)) outcome)
         (catch Throwable _ nil)))
  nil)

(defn decide
  "Judge one raw harness payload. The seam every harness calls.

   Arguments:
     harness - the harness-id whose projection decodes `raw`, e.g. :mcp.
     raw     - that harness's own payload.
   Returns: the decision, encoded by the projection. For an in-process gate
            that is the GuardDecision itself; read `:guard/verdict` and, when
            it is :deny or :warn, `:guard/reason` and `:guard/citations`.
   Total: never nil, never throws. Every path that could not judge the payload
          returns an allow stamped `:guard/enforcing? false` and is counted in
          `status`.
   Mode: in :shadow a :deny or :ask is recorded and returned as an allow
         carrying `:guard/shadowed? true` and `:guard/would-verdict`.
   Ask: an :ask in :enforce goes through `ask/resolve-ask`: a native asker
        harness gets the :ask back to prompt with, any other harness gets an
        :allow on the operator's explicit yes and a :deny otherwise.
   Ledger: every refusal, shadowed or enforced, is written to the durable
           ledger. The EVENT is passed to `apply-mode` for that: the decision
           alone does not say which tool or moment produced it.
   Arming: a guard holding no rules, or whose last successful refresh is
           older than the policy's `:interval-ms`, reloads its sources here,
           cooldown-gated by `:cooldown-ms` (see `refresh-due?`).
   Adoption: before each lookup, compare the host's published projection keys
             and resolved value identities against the last snapshot. A new
             harness or a same-key remount is adopted before decoding; an
             unchanged snapshot avoids re-registration. Without enumeration
             ports, only locally registered projections can be judged.
   Phase: the decision carries the `:guard/phase` it judged, so a projection
          encoding it into a wire shape that names the moment does not have to
          be told which moment that was.
   Enrichment: a decoded event passes through every registered enricher
               (`register-enricher!`) before it is judged, so a rule's pure
               predicate can read facts only an effect could gather.
   Metrics: timed as `[:guard/decide (decide-label event)]` through the
            late-bound hive-ttracking port; a gap records outcome :error."
  [harness raw]
  (let [start (System/nanoTime)
        label (volatile! "-")
        d     (try
                (ensure-armed!)
                (adopt-projections!)
                (if-let [p (registry/projection harness)]
                  (let [event (try
                                (gp/decode-event p raw)
                                (catch Exception e
                                  (log/error e "guard: undecodable payload; the event was NOT judged"
                                             {:harness harness})
                                  ::undecodable))]
                    (cond
                      (= ::undecodable event) (gap! :undecodable-event nil)
                      (nil? event)            {:guard/verdict :allow :guard/enforcing? true}
                      :else                   (let [_     (vreset! label (decide-label event))
                                                    event (enrich event)]
                                                (gp/encode-decision
                                                 p (assoc (ask/resolve-ask (apply-mode (evaluate-event event) event)
                                                                           event
                                                                           (assoc @ask-opts* :now (now-ms)
                                                                                  :projects-of asked-projects))
                                                          :guard/phase (:guard/phase event))))))
                  (gap! :no-projection harness))
                (catch Throwable t
                  ;; FAIL CLOSED. This used to RETHROW: the bb dispatcher caught
                  ;; it and printed {}, and every harness reads {} as "no
                  ;; decision" and runs the call unjudged. A guard that fell
                  ;; over allowed the very call it exists to judge.
                  (record-decide! @label start :error)
                  (try (log/error t "guard: the seam failed; the event was refused"
                                  {:harness harness})
                       (catch Throwable _ nil))
                  (fail-closed-answer harness)))]
    (record-decide! @label start
                    (if (and (map? d) (or (:guard/gap d) (false? (:guard/enforcing? d))))
                      :error
                      :ok))
    d))

(defn denied?
  "True when `decision` refuses the moment it judged."
  [decision]
  (gd/denied? decision))

(defn refresh!
  "Re-read every rule source, so editing the axiom that states a rule is what
   changes what fires. Returns the engine's refresh report, or nil when no
   guard is live.

   A successful re-read restarts the periodic interval (see `refresh-due?`),
   so a guard-rule write that triggered this one does not also pay the seam's
   periodic reload."
  []
  (when-let [g (live-guard!)]
    (let [now    (now-ms)
          report (gp/refresh! g)]
      (when (refreshed? report) (mark-refreshed! g now))
      (log/info "guard: rules refreshed" report)
      report)))

(defn audit!
  "Audit the live guard's admitted rules: their own `:rule/examples`, the
   input-ignored mutant, and over-reach against the benign corpus. Returns a
   `hive-knowledge.guard.examples/AuditReport`, or nil when no guard is live."
  []
  (when-let [g @guard*]
    (gx/audit (gp/rules g))))

;;; ===========================================================================
;;; IAddon
;;; ===========================================================================

(defn- build-guard
  "Construct the live guard for `config`.

   `config` may carry:
     :sources — an explicit seq of IGuardRuleSource, replacing the default.
                The DIP seam: a host with its own rule store, or a test,
                supplies sources here rather than redefining a concretion.
     :memory  — opts for the default memory-axiom source (:directory, :limit).

   The DEFAULT is one source: the axiom's prose is the definition and its
   fenced guard-rule block is its executable projection, so a second hard-coded
   rule set would be a second place for the rule to live."
  [config]
  (engine/make-guard
   (or (seq (:sources config))
       [(memory-source/make-memory-source (:memory config))])))

(def request-contributor
  "The addon key the request verbs are contributed under, on the visible
   route `guard.request-route` names."
  :hive.guard)

(defn- contribute-requests!
  "Offer the guard's REQUEST verbs (waiver, permission) on the visible route,
   so a session that cannot load the hidden `guard` root can still ASK the
   operator. The VARS, as `tools` publishes them, so a reload of this
   namespace reaches the next call. Returns the contributed names."
  []
  (addon-cmds/contribute! route/root request-contributor
                          (guard-tool/request-commands {:request-waiver     #'request-waiver!
                                                        :request-permission #'request-permission!})))

(defn make-addon
  "Create the GuardAddon IAddon instance (addon-id \"hive.guard\")."
  []
  (let [state (atom {:initialized? false})]
    (reify
      proto/IAddon

      (addon-id [_] "hive.guard")

      (addon-type [_] :native)

      (capabilities [_] #{:health-reporting :tools})

      (initialize! [_ config]
        (if (:initialized? @state)
          {:success? true :already-initialized? true}
          (try
            (reset! ports* (select-keys (:runtime/ports config)
                                        [:extension/keys :extension/get]))
            (reset! adopt* {:swept #{}, :sweeps 0, :adopted []})
            (registry/register! (mcp/make-projection))
            ;; Mode, gap/shadow counters and ledger: one fresh core runtime.
            ;; Built FIRST so an unknown mode fails init before anything
            ;; else is installed, as `set-mode!` did here before step-5.
            (open-runtime! config)
            (reset! consent-asks* [])
            (reset! ask-opts* (ask-opts-for config))
            (reset! waivers* {:store {} :waived {}})
            ;; Clock and refresh policy are ports/data from config, so a test
            ;; drives the periodic path by moving a clock, never by sleeping.
            (reset! clock* (or (:clock config) system-clock))
            (reset! policy* (merge default-refresh-policy (:refresh config)))
            (let [g (build-guard config)]
              (reset! guard* g)
              (seat-window! g (now-ms)))
            (adopt-projections!)
            (contribute-requests!)
            (reset! state {:initialized? true})
            (let [n (rule-count)]
              (if (pos? n)
                (log/info "GuardAddon initialized (hive.guard)"
                          {:rules n :mode (mode) :harnesses (registry/harnesses)})
                (log/warn "GuardAddon initialized with ZERO rules, nothing is enforced"
                          {:mode (mode) :harnesses (registry/harnesses)}))
              {:success? true :errors [] :rules n :mode (mode)})
            (catch Exception e
              (log/error "GuardAddon init failed:" (.getMessage e))
              {:success? false :errors [(.getMessage e)]}))))

      (shutdown! [_]
        (when (:initialized? @state)
          ;; Every registration, not just :mcp: the registry is this addon's
          ;; state, and an adopted projection outliving the guard would answer
          ;; `decide` for a harness whose evaluator is gone.
          (registry/clear!)
          (addon-cmds/retract! route/root request-contributor)
          (reset! ports* {})
          (reset! adopt* {:swept #{}, :sweeps 0, :adopted []})
          ;; The re-init path (a remount after `git live`) builds a NEW guard:
          ;; leave its rules behind for it to start from.
          (remember-snapshot! @guard*)
          (reset! guard* nil)
          ;; Drain the ledger, then leave a noop in place so a late `decide`
          ;; racing shutdown records nothing instead of throwing.
          (rt/close! @rt*)
          (reset! state {:initialized? false})
          (log/info "GuardAddon shut down"))
        nil)

      (tools [_]
        ;; The seam over MCP, for a harness outside this JVM. The VARS, for
        ;; the same reason `hooks` publishes #'decide.
        [(guard-tool/tool-def {:decide #'decide :status #'status :request-waiver #'request-waiver!
                                :request-permission #'request-permission!
                                :permissions #'permissions :revoke-permission #'revoke-permission!
                                ;; The harnesses whose own prompt answers an :ask, as configured now:
                                ;; their decide is refused over MCP (review step 4).
                                :native-harness? #(contains? (:native-askers @ask-opts*) %)})])

      (excluded-tools [_] #{})

      (schema-extensions [_] {})

      (hooks [_]
        ;; The seam, published through the host ext registry so a caller can
        ;; find it without naming this namespace. The registry walks these keys
        ;; and deregisters them on shutdown. The VAR, not its value: a caller
        ;; that captured the value would keep calling the code this namespace
        ;; held when the addon mounted.
        {gp/decide-ext-key #'decide})

      (health [_]
        (let [s (status)]
          (cond
            (not (:initialized? @state))
            {:status :down :details (assoc s :reason "not initialized")}

            (not (:armed? s))
            {:status :degraded
             :details (assoc s :reason "no rules loaded, nothing is judged")}

            (seq (:gaps s))
            {:status :degraded
             :details (assoc s :reason "events were allowed without being judged")}

            :else {:status :ok :details s}))))))

;;; ===========================================================================
;;; Mount (META-INF/hive-addons/hive-guard.edn constructor)
;;; ===========================================================================

(defn addon-ctor
  "Pure constructor for the `hive.guard` IAddon - (config -> IAddon).

   The mounter resolves this through META-INF/hive-addons/hive-guard.edn
   (:addon/init-fn) and then drives register!/initialize! itself, injecting
   :runtime/ports into the initialize! config. Mounting from a manifest, not a
   hive.knowledge post-init hook, is what lets `hot reload hive.guard` reload
   the guard alone. `config` is ignored here: initialize! receives it."
  [_config]
  (make-addon))
