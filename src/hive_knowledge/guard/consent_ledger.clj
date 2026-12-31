;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.consent-ledger
  "The record of every operator ask the guard made, granted AND refused
   (card WAIVER-CONSENT-3).

   The guard's durable ledger (hive-guard.core.ledger) records refusals of
   tool calls and counts every line as one; a consent grant there would read
   as a deny. Consent asks therefore get their own rows:

     :kind         :waiver | :permission | :ask
     :outcome      :granted | :refused
     :asked-by     who asked, AS CLAIMED: for a waiver or a permission, the
                   session the agent named in its own request; for a floor
                   :ask, the event's agent id, else its session id
     :asked-by-source  where :asked-by came from, never a verification:
                   :claimed (a waiver or permission: the agent's own words,
                   nothing checks that the caller is that session), or for
                   a floor :ask the event's :agent/id-source (how the
                   transport resolved the agent id, see hive-guard.core.caller),
                   else :session (the harness's session id). No row says
                   :verified: the consent path authenticates no caller.
     :session :rule :project :minutes :reason   what was asked for
     :backend      the backend the answer names whenever it is known: the
                   one that answered the yes (`approved-via`), or on a
                   refusal the identity the refusal names (`:surface`, e.g.
                   a port's :approved-via that is not a human surface, or the
                   notify backend that declined); nil when none is known
     :approver :channel                         who and through what
     :refusal      the refusal reason (guard.consent/refusal-reasons)
     :answer-ms    how long the operator took to answer
     :at           epoch ms the answer came back

   PORT. A recorder is a plain fn (row -> any). `ask!` takes one and calls it
   once per ask; a recorder that throws costs the row, never the answer.
   `recorder` builds the one the addon uses: a bounded in-memory ring and,
   when given a path, one EDN line per row appended to that file."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-knowledge.guard.consent :as consent]
            [malli.core :as m]
            [taoensso.timbre :as log]))

(def Row
  "One consent ask, as `row` builds it."
  (m/schema
   [:map {:closed false}
    [:kind [:enum :waiver :permission :ask]]
    [:outcome [:enum :granted :refused]]
    [:asked-by [:maybe :string]]
    [:asked-by-source :keyword]
    [:backend [:maybe consent/SurfaceId]]
    [:answer-ms :int]
    [:at :int]]))

(defn- kw-text [k] (when (some? k) (if (keyword? k) (subs (str k) 1) (str k))))

(defn row
  "The row for one ask: `base` says what was asked ({:kind :asked-by
   :session :rule :project :minutes :reason}), `res` is guard.consent/ask!'s
   answer, the ask ran from `t0` to `t1` (epoch ms). Pure."
  [base res t0 t1]
  (let [ev  (when (r/ok? res) (:ok res))
        ok? (consent/valid-evidence? ev)]
    (cond-> (merge (select-keys base [:kind :session :rule :project :minutes :reason :tool])
                   {:outcome   (if ok? :granted :refused)
                    :asked-by  (some-> (or (:asked-by base) (:session base)) str)
                    :asked-by-source (or (:asked-by-source base) :claimed)
                    :backend   (if ok?
                                 (consent/approved-via ev)
                                 (let [s (when (map? res) (:surface res))]
                                   (when (consent/surface-id? s) s)))
                    :answer-ms (max 0 (- (long t1) (long t0)))
                    :at        (long t1)})
      (keyword? (:rule base)) (update :rule kw-text)
      ok?       (assoc :approver (:consent/approver ev)
                       :channel  (:consent/channel ev))
      (not ok?) (assoc :refusal (or (when (map? res) (:reason res))
                                    (when (map? res) (consent/refusal-reason res))
                                    :refused)
                       :message (when (map? res) (:message res))))))

(m/=> row [:=> [:cat :map :any :int :int] Row])

(defn ask!
  "guard.consent/ask! `request` through `asker`, then hand `record` the row
   for that ask (see `row`; `base` says what was asked). Answers exactly what
   guard.consent/ask! answers. The ask is timed on the wall clock, the clock
   guard.consent/ask! checks the evidence's freshness against. Never throws:
   a recorder that throws is logged and the answer stands. `surface-of`
   (nil: guard.consent/registry-surface) judges a port's :approved-via."
  ([record asker request base] (ask! record asker request base nil))
  ([record asker request base surface-of]
   (let [t0  (System/currentTimeMillis)
         res (consent/ask! asker request #(System/currentTimeMillis) surface-of)
         t1  (System/currentTimeMillis)]
     (when record
       (try (record (row base res t0 t1))
            (catch Throwable t
              (log/warn t "guard: the consent ledger could not record an ask; the answer stands"
                        {:kind (:kind base)}))))
     res)))

(def ring-capacity
  "How many consent rows the in-memory ring keeps."
  256)

(defn path-for
  "The consent ledger file beside the guard ledger at `ledger-path`:
   guard-ledger.ednl -> guard-ledger-consent.ednl. nil for anything but a
   non-blank string. Pure."
  [ledger-path]
  (when (and (string? ledger-path) (not (str/blank? ledger-path)))
    (if (str/ends-with? ledger-path ".ednl")
      (str (subs ledger-path 0 (- (count ledger-path) 5)) "-consent.ednl")
      (str ledger-path "-consent.ednl"))))

(m/=> path-for [:=> [:cat :any] [:maybe :string]])

(defn recorder
  "A recorder fn (row -> nil) keeping the last `ring-capacity` rows in `ring*`
   (an atom of a vector) and, when `path` is a string, appending each row to
   that file as one EDN line. A failed append is logged; the ring still has
   the row."
  [ring* path]
  (fn [row]
    (swap! ring* (fn [v] (let [v (conj (vec v) row)]
                           (if (> (count v) ring-capacity)
                             (subvec v (- (count v) ring-capacity))
                             v))))
    (when (string? path)
      (try
        (let [f (io/file path)]
          (io/make-parents f)
          (locking ring*
            (spit f (prn-str row) :append true)))
        (catch Exception e
          (log/warn e "guard: consent ledger append failed" {:path path}))))
    nil))
