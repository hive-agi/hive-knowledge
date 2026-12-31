;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.distill.core
  "Orchestrator of the distill stage (plan KG-LIFECYCLE, decision D3): ask a
   crystallizer about a synthetic cluster, write ONE pending emerged entry or
   record the refusal on the synthetic, under per-wrap and per-day caps.

   Every effect goes through an injected PORTS map (see `Ports`):
     :crystallize     (fn [view members]) -> CrystallizerAnswer
     :read-synthetic  (fn [synth-id]) -> :kg-synthetic/* entity or nil
     :read-synthetics (fn [scope]) -> seq of entities
     :read-entry      (fn [entry-id]) -> memory entry or nil
     :write-entry!    (fn [EntryDraft]) -> new entry id (derived-from edges included)
     :record!         (fn [synth-id {:status :reason :entry-id :at}]) -> any
     :clock           (fn []) -> epoch millis
     :ledger          (optional) a distill.ledger/ILedgerStore
   and the mutable budget lives in a STATE atom (see `new-state`), so the
   emergence listener and the backlog sweep spend from one per-wrap budget.
   With a :ledger port the per-day count is loaded from it before every
   reservation and saved after every spend or refund, so the per-day cap
   survives a restart.

   Idempotent per synthetic: a recorded :distill-status is never asked again,
   and a synthetic in flight is not asked twice. When no model answers (a
   missing key, an unreachable provider, an enclave gate refusal: the port
   answers :cause :unavailable, or throws) the outcome is :skipped with
   :cause :unavailable: nothing recorded, the reserved call refunded, so it
   costs no cap slot, and a sweep stops there. A failed write records
   nothing and still counts against the caps. Nothing here throws."
  (:require [hive-knowledge.distill.crystallize :as cz]
            [hive-knowledge.distill.ledger :as ledger]
            [hive-knowledge.distill.schema :as ds]
            [malli.core :as m]
            [taoensso.timbre :as log]))

;; =============================================================================
;; Schemas
;; =============================================================================

(def Ports
  "The effects the orchestrator calls (see ns doc)."
  [:map
   [:crystallize ifn?]
   [:read-synthetic ifn?]
   [:read-synthetics {:optional true} ifn?]
   [:read-entry ifn?]
   [:write-entry! ifn?]
   [:record! ifn?]
   [:clock ifn?]
   [:ledger {:optional true} ledger/LedgerStore]])

(def Config
  "The [:kg-lifecycle :distill] config the orchestrator reads."
  [:map
   [:enabled? {:optional true} :boolean]
   [:per-wrap-cap {:optional true} nat-int?]
   [:per-day-cap {:optional true} nat-int?]
   [:sweep-batch {:optional true} nat-int?]
   [:entry-duration {:optional true} :string]])

(def State
  "Budget state: today's ledger, calls spent in the current wrap, and the
   synthetics being asked right now."
  [:map
   [:ledger [:maybe ds/Ledger]]
   [:wrap-used nat-int?]
   [:in-flight [:set :string]]])

(def Outcome
  "What one synthetic came to."
  [:map
   [:synth-id :string]
   [:outcome [:enum :created :refused :skipped :error]]
   [:entry-id {:optional true} :string]
   [:reason {:optional true} :string]
   [:cause {:optional true} [:enum :unavailable]]])

(def SweepResult
  "Tally of one sweep."
  [:map
   [:enabled? :boolean]
   [:asked {:optional true} nat-int?]
   [:created {:optional true} nat-int?]
   [:refused {:optional true} nat-int?]
   [:skipped {:optional true} nat-int?]
   [:errors {:optional true} nat-int?]
   [:outcomes {:optional true} [:vector Outcome]]])

;; =============================================================================
;; Budget (pure transitions + one atom)
;; =============================================================================

(defn empty-state
  "A fresh budget state value."
  []
  {:ledger nil :wrap-used 0 :in-flight #{}})

(m/=> empty-state [:=> [:cat] State])

(defn new-state
  "A fresh budget state atom."
  []
  (atom (empty-state)))

(m/=> new-state [:=> [:cat] [:fn #(instance? clojure.lang.IAtom %)]])

(defn reserve
  "Pure: `state` with one call reserved for `synth-id` at `now-ms`, or nil
   when the caps leave no allowance or `synth-id` is already in flight."
  [state now-ms cfg synth-id]
  (when (and (not (contains? (:in-flight state) synth-id))
             (pos? (cz/allowance (:ledger state) now-ms (:wrap-used state) cfg)))
    (-> state
        (update :ledger cz/ledger-spend now-ms 1)
        (update :wrap-used inc)
        (update :in-flight conj synth-id))))

(m/=> reserve [:=> [:cat State :int [:maybe Config] :string] [:maybe State]])

(defn release
  "Pure: `state` with `synth-id` no longer in flight (its spend stays)."
  [state synth-id]
  (update state :in-flight disj synth-id))

(m/=> release [:=> [:cat State :string] State])

(defn refund
  "Pure: `state` with one reserved call given back at `now-ms`: the
   synthetic was skipped before any crystallizer call, so it costs nothing."
  [state now-ms]
  (-> state
      (update :ledger (fn [ledger]
                        (update (cz/ledger-today ledger now-ms) :count #(max 0 (dec %)))))
      (update :wrap-used #(max 0 (dec %)))))

(m/=> refund [:=> [:cat State :int] State])

(defn begin-wrap
  "Pure: `state` at the start of a wrap: the per-wrap spend is back to zero."
  [state]
  (assoc state :wrap-used 0))

(m/=> begin-wrap [:=> [:cat State] State])

(defn- load-ledger!
  "Fold the stored ledger into `state-atom` (higher count of today wins).
   A failing store is logged and ignored: the in-process count stands."
  [ports state-atom now-ms]
  (when-let [store (:ledger ports)]
    (try
      (let [stored (ledger/load-ledger store)]
        (swap! state-atom update :ledger ledger/merge-ledgers stored now-ms))
      (catch Throwable t
        (log/warn "distill: ledger load failed" {:error (ex-message t)})))))

(defn- save-ledger!
  "Store the ledger in `state` through the :ledger port, if any. A failing
   store is logged and ignored."
  [ports state]
  (when-let [store (:ledger ports)]
    (when-let [l (:ledger state)]
      (try (ledger/save-ledger! store l)
           (catch Throwable t
             (log/warn "distill: ledger save failed" {:error (ex-message t)}))))))

(defn- reserve!
  [ports state-atom now-ms cfg synth-id]
  (load-ledger! ports state-atom now-ms)
  (let [[old new] (swap-vals! state-atom
                              (fn [s] (or (reserve s now-ms cfg synth-id) s)))
        ok?       (not= old new)]
    (when ok? (save-ledger! ports new))
    ok?))

;; =============================================================================
;; One synthetic
;; =============================================================================

(defn- safe-crystallize
  [ports view members]
  (try
    (let [answer ((:crystallize ports) view members)]
      (if (m/validate ds/CrystallizerAnswer answer)
        answer
        {:action :refuse :cause :malformed
         :reason (str "crystallizer port answered an invalid shape: " (pr-str answer))}))
    (catch Throwable t
      {:action :refuse :cause :unavailable
       :reason (str "crystallizer failed: " (ex-message t))})))

(defn- live-members
  [ports view]
  (into []
        (keep (fn [id]
                (when-let [e (try ((:read-entry ports) id) (catch Throwable _ nil))]
                  (cz/entry->member (assoc e :id (or (:id e) id))))))
        (:members view)))

(defn- outcome
  [synth-id kind & {:as more}]
  (merge {:synth-id synth-id :outcome kind} more))

(defn- write-and-record!
  [ports cfg view answer]
  (let [id    (:id view)
        draft (cz/entry-draft view answer cfg)
        eid   ((:write-entry! ports) draft)]
    (if (and (string? eid) (seq eid))
      (do ((:record! ports) id {:status :created :entry-id eid :at ((:clock ports))})
          (outcome id :created :entry-id eid))
      (outcome id :error :reason "memory write answered no entry id"))))

(defn crystallize-one!
  "Ask about ONE synthetic (an entity map or a synth id) and act on the
   answer. Does not touch the budget; callers reserve first (see
   `try-crystallize!`). Never throws."
  [ports cfg synth]
  (let [entity (if (string? synth)
                 (try ((:read-synthetic ports) synth) (catch Throwable _ nil))
                 synth)]
    (if-not entity
      (outcome (if (string? synth) synth "?") :skipped :reason "synthetic not found")
      (let [view (cz/synthetic->view entity)
            id   (:id view)]
        (cond
          (some? (:distill-status view))
          (outcome id :skipped :reason (str "already " (name (:distill-status view))))

          (not (cz/eligible? view nil))
          (outcome id :skipped :reason (str "member count " (count (:members view))
                                            " outside the eligible range"))

          :else
          (let [members (live-members ports view)]
            (if (< (count members) cz/default-min-members)
              (let [reason (str "only " (count members) " live members")]
                ;; Recorded, or the same dead cluster is selected by every sweep.
                (try ((:record! ports) id {:status :refused :reason reason
                                           :at ((:clock ports))})
                     (catch Throwable t
                       (log/warn "distill: record failed" {:synth-id id :error (ex-message t)})))
                (outcome id :skipped :reason reason))
              (let [answer (safe-crystallize ports view members)]
                (try
                  (case (:action answer)
                    :create (write-and-record! ports cfg view answer)
                    :refuse (if (= :unavailable (:cause answer))
                              ;; No model answered (missing key, unreachable
                              ;; provider, gate refusal): nothing recorded, and
                              ;; :skipped so try-crystallize! refunds the call.
                              (outcome id :skipped :cause :unavailable :reason (:reason answer))
                              (do ((:record! ports) id {:status :refused
                                                        :reason (:reason answer)
                                                        :at ((:clock ports))})
                                  (outcome id :refused :reason (:reason answer)))))
                  (catch Throwable t
                    (log/warn "distill: write or record failed" {:synth-id id :error (ex-message t)})
                    (outcome id :error :reason (str "write failed: " (ex-message t)))))))))))))

(m/=> crystallize-one! [:=> [:cat Ports [:maybe Config] [:or :string :map]] Outcome])

(defn try-crystallize!
  "Reserve one call in `state-atom` for `synth-id`, then crystallize it.
   Answers nil when disabled, over the caps or already in flight. A
   :skipped outcome gives its reserved call back, in the state and in the
   :ledger port."
  [ports cfg state-atom synth-id]
  (when (and (:enabled? cfg)
             (reserve! ports state-atom ((:clock ports)) cfg synth-id))
    (try
      (let [out (crystallize-one! ports cfg synth-id)]
        (when (= :skipped (:outcome out))
          (save-ledger! ports (swap! state-atom refund ((:clock ports)))))
        out)
      (finally (swap! state-atom release synth-id)))))

(m/=> try-crystallize! [:=> [:cat Ports [:maybe Config] :any :string] [:maybe Outcome]])

;; =============================================================================
;; Sweep
;; =============================================================================

(defn- tally
  [outcomes]
  (let [f (frequencies (map :outcome outcomes))]
    {:enabled? true
     :asked    (count outcomes)
     :created  (get f :created 0)
     :refused  (get f :refused 0)
     :skipped  (get f :skipped 0)
     :errors   (get f :error 0)
     :outcomes (vec outcomes)}))

(defn sweep!
  "Backlog sweep for `scope`: select at most :sweep-batch never-asked
   synthetics, then crystallize them one by one while the caps allow. The
   sweep stops at the first outcome with :cause :unavailable: no provider
   answers, so asking the rest would only repeat the failure.
   Disabled config does nothing at all (not even the synthetic read)."
  [ports cfg state-atom scope]
  (if-not (:enabled? cfg)
    {:enabled? false}
    (let [views      (mapv cz/synthetic->view ((:read-synthetics ports) scope))
          candidates (cz/select-candidates views nil {:limit (or (:sweep-batch cfg) 25)})]
      (tally (reduce (fn [acc {:keys [id]}]
                       (if-let [out (try-crystallize! ports cfg state-atom id)]
                         (let [acc (conj acc out)]
                           (if (= :unavailable (:cause out)) (reduced acc) acc))
                         acc))
                     []
                     candidates)))))

(m/=> sweep! [:=> [:cat Ports [:maybe Config] :any [:maybe :string]] SweepResult])
