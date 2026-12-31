;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.consent
  "Evidence that the OPERATOR said yes, and why a request was refused.

   an earlier bug report: a guard waiver answered granted? true
   at once with no operator yes visible. The grant was read off the SHAPE of
   the consent answer ({:ok ...}) and stamped `:granted-by :human` by code,
   so nothing in it could show that a person was asked.

   Here a grant needs an `Evidence` value, reported by the consent channel
   that asked:

     :consent/channel         the IConsent channel that asked (it must be
                              the configured asker's own channel)
     :consent/surface         the surface the question was put on and
                              answered from (hive-notify backend id)
     :consent/approver        who answered, as the channel reports it
     :consent/answer          :allow, nothing else
     :consent/human-surface?  true: the surface answers only after a person
                              acts on a device
     :consent/asked-at        epoch ms the question was put
     :consent/answered-at     epoch ms the answer came, not before asked-at
     :consent/request         the very request that was asked

   `ask!` turns any other answer into a refusal naming one reason:
   :no-surface (nothing could put the question to a person), :declined (the
   operator said no), :timeout (asked, nobody answered in time),
   :no-evidence (an answer that does not prove a person said yes to THIS
   request), :invalid-request, :channel-failed (it threw)."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-knowledge.host.cloak :as cloak]
            [malli.core :as m]))

(def ^:private identity-name-re
  "One name part of a backend identity: ASCII letter or digit first, then up
   to 63 of letters, digits, dot, underscore and dash. The same conservative
   grammar hive-cloak adopts for :approved-via (PR #34): nothing invisible,
   nothing non-ASCII, nothing blank, nothing over-long."
  #"^[A-Za-z0-9][A-Za-z0-9._-]{0,63}$")

(defn identity-name?
  "True when `s` is one name part of a backend identity. Pure."
  [s]
  (boolean (and (string? s) (re-matches identity-name-re s))))

(m/=> identity-name? [:=> [:cat :any] :boolean])

(defn surface-id?
  "True when `k` is a backend identity: a keyword whose name, and namespace
   when it has one, are `identity-name?`. The one definition the port check
   and the Evidence schema share. Pure."
  [k]
  (boolean (and (keyword? k)
                (identity-name? (name k))
                (or (nil? (namespace k)) (identity-name? (namespace k))))))

(m/=> surface-id? [:=> [:cat :any] :boolean])

(def SurfaceId
  "A backend identity (`surface-id?`)."
  [:fn {:error/message "a backend identity: [A-Za-z0-9][A-Za-z0-9._-]{0,63}, ASCII"} surface-id?])

(defn surface-identity
  "`v`, a keyword or a string naming a backend, as a `surface-id?` keyword,
   or nil when it is not one. A string is read whole, never trimmed, so a
   padded or invisible-character name is not an identity. A \"ns/name\"
   string is read as a qualified keyword. Pure."
  [v]
  (let [k (cond
            (keyword? v) v
            (string? v)  (let [i (.indexOf ^String v "/")]
                           (if (pos? i)
                             (keyword (subs v 0 i) (subs v (inc i)))
                             (keyword v)))
            :else        nil)]
    (when (surface-id? k) k)))

(m/=> surface-identity [:=> [:cat :any] [:maybe :keyword]])

(def Evidence
  "Proof that a consent channel put a request to a person and got Allow."
  (m/schema
   [:and
    [:map {:closed false}
     [:consent/channel :keyword]
     [:consent/surface SurfaceId]
     [:consent/approver [:and :string [:fn {:error/message "a named approver"} (complement str/blank?)]]]
     [:consent/answer [:= :allow]]
     [:consent/human-surface? [:= true]]
     [:consent/asked-at :int]
     [:consent/answered-at :int]
     [:consent/request :map]
     [:consent/approved-via {:optional true} SurfaceId]]
    [:fn {:error/message "answered no earlier than asked"}
     (fn [{:consent/keys [asked-at answered-at]}] (<= (long asked-at) (long answered-at)))]]))

(defn valid-evidence?
  "True when `ev` is `Evidence`. Pure."
  [ev]
  (m/validate Evidence ev))

(m/=> valid-evidence? [:=> [:cat :any] :boolean])

(defn approved-via
  "The backend that answered the yes `ev` proves: its `:consent/approved-via`,
   else its `:consent/surface` (the surface the question was answered from).
   nil when `ev` names neither as a keyword. Pure."
  [ev]
  (let [v (when (map? ev) (or (:consent/approved-via ev) (:consent/surface ev)))]
    (when (keyword? v) v)))

(m/=> approved-via [:=> [:cat :any] [:maybe :keyword]])

(def SurfaceVerdict
  "What a `:surface-of` port says of a backend identity: `{:human? true}`
   only when the hive-notify registry declares that backend a human surface;
   otherwise `{:human? false :reason r}`, r one of :unknown-backend,
   :not-human-surface, :hive-notify-absent, :registry-failed."
  [:map [:human? :boolean] [:reason {:optional true} :keyword]])

(defn- notify-fns
  "hive-notify's registry reads, resolved now, or nil when hive-notify is not
   loadable. hive-knowledge does not depend on hive-notify; the host loads it."
  []
  (try
    (let [backends (requiring-resolve 'hive-notify.registry/current-backends)
          human?   (requiring-resolve 'hive-notify.ask/human-surface?)
          id-of    (requiring-resolve 'hive-spi.notify/notify-id)]
      (when (and backends human? id-of)
        {:backends backends :human? human? :id-of id-of}))
    (catch Throwable _absent nil)))

(defn registry-surface
  "The production `:surface-of` port: what hive-notify's registry declares,
   read at decision time, of the backend `via` (a `surface-id?` keyword). The
   same source the notify asker trusts: `hive-notify.registry/current-backends`
   (the pinned backends, else the default set built now), each backend's
   `hive-spi.notify/notify-id`, and `hive-notify.ask/human-surface?` of that
   backend object (protocol IAskSurface; a backend that does not implement it
   is not a human surface). Read-only. Several backends with one id are human
   only when every one of them is. Never throws."
  [via]
  (if-let [{:keys [backends human? id-of]} (notify-fns)]
    (try
      (let [named (filterv #(= via (try (id-of %) (catch Throwable _ nil))) (backends))]
        (cond
          (empty? named)
          {:human? false :reason :unknown-backend}

          (every? #(true? (try (human? %) (catch Throwable _ false))) named)
          {:human? true}

          :else
          {:human? false :reason :not-human-surface}))
      (catch Throwable _
        {:human? false :reason :registry-failed}))
    {:human? false :reason :hive-notify-absent}))

(m/=> registry-surface [:=> [:cat :keyword] SurfaceVerdict])

(def ^:private surface-why
  {:unknown-backend    "is an unknown backend: the hive-notify registry has no backend with that id"
   :not-human-surface  "is not a human surface: the hive-notify registry does not declare that a person must act on it"
   :hive-notify-absent "cannot be checked: hive-notify is not loaded, so no registry can say it is a human surface"
   :registry-failed    "cannot be checked: reading the hive-notify registry failed"})

(defn port-answer
  "The consent port's answer `res` to `request`, read under the consent port
   contract (WAIVER-CONSENT-2): a yes is `{:ok :granted :approved-via <backend
   id>}`. hive-knowledge never asserts that the backend is a human surface on
   its own: such a yes becomes `Evidence` (on channel `ch`, asked at
   `asked-at`, answered at `answered-at`, approved by the OS account `user`
   at that backend) only when

     :approved-via is a backend identity (`surface-identity`), and
     `surface-of` ((fn [identity] -> SurfaceVerdict), production
     `registry-surface`) says that identity is a human surface.

   Anything else is refused :consent/no-evidence with a message naming the
   surface and why, carrying `:surface` when the identity is usable. Any
   other answer (an Evidence ok, an err, any other ok value) is returned
   unchanged for `evidence-for` to judge. Pure but for `surface-of`."
  [ch request res asked-at answered-at user surface-of]
  (if (and (map? res) (= :granted (:ok res)))
    (let [raw (:approved-via res)
          via (surface-identity raw)]
      (cond
        (nil? raw)
        (r/err :consent/no-evidence
               {:message "the consent port granted without :approved-via, naming no surface a person answered on"})

        (nil? via)
        (r/err :consent/no-evidence
               {:message (str "the consent port granted via " (pr-str raw)
                              ", which is not a backend identity ([A-Za-z0-9][A-Za-z0-9._-]{0,63}, ASCII)")})

        :else
        (let [verdict (try (surface-of via)
                           (catch Throwable _ {:human? false :reason :registry-failed}))]
          (if (true? (:human? verdict))
            (r/ok {:consent/channel        ch
                   :consent/surface        via
                   :consent/approved-via   via
                   :consent/approver       (str user "@" (name via))
                   :consent/answer         :allow
                   :consent/human-surface? true
                   :consent/asked-at       (long asked-at)
                   :consent/answered-at    (long answered-at)
                   :consent/request        request})
            (r/err :consent/no-evidence
                   {:surface via
                    :message (str "the consent port granted via " via ", which "
                                  (get surface-why (:reason verdict) (get surface-why :not-human-surface)))})))))
    res))

(m/=> port-answer [:=> [:cat :any :map :any :int :int :string ifn?] :any])

(def ^:private os-user
  (delay (or (System/getProperty "user.name") "operator")))

(def refusal-reasons
  "Every reason a request may be refused for."
  #{:no-surface :declined :timeout :no-evidence :invalid-request :channel-failed :refused})

(defn refusal-reason
  "The reason the consent answer `res` (an err) refused. hive-cloak's
   NotifyConsent says all three outcomes as :seal/denied and tells them apart
   only in its message; those messages are read here, with or without the
   surface it names after the outcome (`declined via <surface>`, `no answer
   from <surfaces>`). Pure."
  [{:keys [error message reason]}]
  (let [msg (str/lower-case (str message))]
    (cond
      (contains? refusal-reasons reason)                        reason
      (= :consent/no-surface error)                             :no-surface
      (= :consent/declined error)                               :declined
      (= :consent/timeout error)                                :timeout
      (= :consent/no-evidence error)                            :no-evidence
      (= :seal/invalid-request error)                           :invalid-request
      (re-find #"no notification surface can ask|no consent channel|not on the classpath|addon is not loaded" msg)
      :no-surface
      (re-find #"declined(\s+via\s+.*)?\s*$" msg)                :declined
      (re-find #"no answer(\s+from\s+.*)?\s*$" msg)              :timeout
      :else                                                     :refused)))

(m/=> refusal-reason [:=> [:cat [:map {:closed false}]] (into [:enum] refusal-reasons)])

(defn- refuse [reason message]
  (r/err :consent/refused {:reason reason :message message}))

(defn evidence-for
  "Ok with the evidence in the consent answer `res`, when it proves that a
   person, through `channel`, said yes to exactly `request`; else a refusal
   naming why. Pure."
  [channel request res]
  (cond
    (not (map? res))
    (refuse :no-evidence "the consent channel answered nothing readable")

    (not (contains? res :ok))
    (let [reason (refusal-reason res)]
      (refuse reason (str (name reason) ": " (or (:message res) (some-> (:error res) name) "no answer"))))

    (not (valid-evidence? (:ok res)))
    (refuse :no-evidence
            "the consent channel answered yes without evidence that it asked a person (channel, surface, approver, asked-at, answered-at)")

    (not= channel (:consent/channel (:ok res)))
    (refuse :no-evidence (str "the yes names channel " (:consent/channel (:ok res))
                              ", not the configured channel " channel))

    (not= request (:consent/request (:ok res)))
    (refuse :no-evidence "the yes answers a different question than the one asked")

    :else (r/ok (:ok res))))

(m/=> evidence-for [:=> [:cat :any :map :any] :map])

(def freshness-slack-ms
  "How far past the end of the ask a channel's answered-at may lie (clock
   skew between the asker and this JVM)."
  5000)

(defn fresh?
  "True when evidence `ev` was asked and answered inside the ask that ran from
   `t0` to `t1` (epoch ms): t0 <= asked-at <= answered-at <= t1 + slack.
   Evidence from the future, from before the ask, or negative is stale or
   forged (review 20261204185354-1ce6b7a8, step 6). Pure."
  [ev t0 t1]
  (let [{:consent/keys [asked-at answered-at]} ev]
    (boolean (and (int? asked-at) (int? answered-at)
                  (<= (long t0) (long asked-at) (long answered-at)
                      (+ (long t1) freshness-slack-ms))))))

(m/=> fresh? [:=> [:cat :map :int :int] :boolean])

(defn ask!
  "Put `request` to the operator through `asker` (an IConsent, see
   hive-knowledge.host.cloak). Ok with the `Evidence` of their yes, asked and
   answered while this call ran (`fresh?`), or
   {:error :consent/refused :reason <refusal-reasons> :message}. `clock`
   (epoch ms, default the wall clock) is read before and after the ask.
   `surface-of` (default `registry-surface`) judges the backend a consent
   port's `{:ok :granted :approved-via X}` names (`port-answer`); a refusal
   for that carries `:surface` X when X is an identity. Never throws."
  ([asker request] (ask! asker request #(System/currentTimeMillis)))
  ([asker request clock] (ask! asker request clock registry-surface))
  ([asker request clock surface-of]
   (if (nil? asker)
     (refuse :no-surface "no consent channel is configured")
     (try
       (let [t0  (long (clock))
             ch  (cloak/channel asker)
             raw (cloak/ask! asker request)
             t1  (long (clock))
             pa  (port-answer ch request raw t0 t1 @os-user (or surface-of registry-surface))
             res (cond-> (evidence-for ch request pa)
                   (and (map? pa) (:surface pa)) (assoc :surface (:surface pa)))]
         (if (and (r/ok? res) (not (fresh? (:ok res) t0 t1)))
           (refuse :no-evidence
                   (str "the yes was not asked and answered during this ask (" t0 ".." t1
                        "): asked-at " (:consent/asked-at (:ok res))
                        ", answered-at " (:consent/answered-at (:ok res))))
           res))
       ;; Throwable, not Exception: an Error from a consent port (an
       ;; AssertionError, a NoClassDefFoundError) is a refusal too, never an
       ;; escape that leaves the ask unjudged (review 20261204185354-1ce6b7a8,
       ;; step 5).
       (catch Throwable e
         (refuse :channel-failed (str "the consent channel failed: " (ex-message e))))))))

(m/=> ask! [:function [:=> [:cat :any :map] :map] [:=> [:cat :any :map ifn?] :map]
            [:=> [:cat :any :map ifn? [:maybe ifn?]] :map]])

;;; ---------------------------------------------------------------------------
;;; The notify channel, asking through hive-notify and keeping what it reports

(def default-timeout-ms
  "How long the operator has to answer a guard question."
  120000)

(defn notify-question
  "The hive-notify question for a `:guard-ask` request: Allow or Deny. Pure."
  [{:keys [tool call rule-id reason]} timeout-ms]
  {:summary    "Guard permission request"
   :body       (str "Agent asks to run " tool " " call ". Guard " rule-id " asks you first: " reason " Allow? ")
   :choices    [[:allow "Allow"] [:deny "Deny"]]
   :timeout-ms timeout-ms})

(defn- guard-ask? [{:keys [kind tool rule-id reason]}]
  (and (= :guard-ask kind)
       (every? #(and (string? %) (not (str/blank? %))) [tool rule-id reason])))

(defn notify-evidence
  "The consent answer for `request` from hive-notify's `ask-first!` answer
   `res` ({:answer :backend :asked :human-surface?}), asked at `asked-at` and
   back at `answered-at`. The approver is the OS account `user` at the
   surface that answered: hive-notify reports which surface, never which
   person. Pure."
  [request res asked-at answered-at user]
  (let [{:keys [answer backend asked human-surface?]} res]
    (cond
      (and (= :allow answer) (true? human-surface?) (keyword? backend))
      (r/ok {:consent/channel        :notify
             :consent/surface        backend
             :consent/approver       (str user "@" (name backend))
             :consent/answer         :allow
             :consent/human-surface? true
             :consent/asked-at       (long asked-at)
             :consent/answered-at    (long answered-at)
             :consent/request        request})

      (= :allow answer)
      (r/err :consent/no-evidence
             (cond-> {:message (str "Allow came from " (pr-str backend) ", which is not a surface only a person can answer")}
               (surface-id? backend) (assoc :surface backend)))

      (some? answer)
      (r/err :consent/declined (cond-> {:message (str "declined on " (pr-str backend))}
                                 (surface-id? backend) (assoc :surface backend)))

      (seq asked)
      (r/err :consent/timeout {:message (str "no answer on " (str/join ", " (map pr-str asked)))})

      :else
      (r/err :consent/no-surface {:message "no notification surface can ask"}))))

(m/=> notify-evidence [:=> [:cat :map [:maybe :map] :int :int :string] :map])

(defn notify-asker
  "An IConsent on channel :notify that asks through hive-notify's
   `ask-first!` and answers with `Evidence`. opts: :ask-first (0-arg fn
   returning ask-first!, or nil), :clock (epoch ms), :timeout-ms, :user."
  ([] (notify-asker {}))
  ([{:keys [ask-first clock timeout-ms user]
     :or   {ask-first  #(try (requiring-resolve 'hive-notify.registry/ask-first!)
                             (catch Throwable _absent nil))
            clock      #(System/currentTimeMillis)
            timeout-ms default-timeout-ms
            user       (or (System/getProperty "user.name") "operator")}}]
   (cloak/local-asker
    :notify
    (fn [request]
      (cond
        (not (guard-ask? request))
        (r/err :seal/invalid-request {:message "a guard ask needs the tool, the rule and its reason"})

        :else
        (if-let [ask (ask-first)]
          (let [t0  (long (clock))
                res (try (ask (notify-question request timeout-ms))
                         (catch Throwable _ {:answer nil :asked []}))
                t1  (long (clock))]
            (notify-evidence request res t0 t1 user))
          (r/err :consent/no-surface {:message "hive-notify is not on the classpath"})))))))

(defn asker-for
  "The asker the guard uses for configured channel `ch`: \"notify\" (the
   default) or the retired \"emacs\" ask through hive-notify with evidence;
   anything else refuses every request."
  [ch]
  (case (some-> ch name str/trim str/lower-case)
    ("notify" "emacs") (notify-asker)
    (cloak/deny-consent)))
