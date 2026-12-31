;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.distill.live
  "Boundary: the distill stage wired to the live host.

   - `live-ports`  the orchestrator's ports over the host KG (synthetic reads,
                   the verdict transact), memory (entry read, `memory add`
                   handler, derived-from edges) and the configured
                   crystallizer adapter.
   - `on-synthetic-created!` the emergence listener (amendment A3).
   - `begin-wrap!` / `post-wrap-sweep!` the post-wrap calls (amendment A6).
   - `install!`    registers the listener; called from init's post-init hooks.

   Disabled config ([:kg-lifecycle :distill :enabled?] not true) means every
   entry point returns after reading the config: no LLM call, no write, no
   KG read."
  (:require [clojure.data.json :as json]
            [hive-knowledge.catchup.resolve :as resolve]
            [hive-knowledge.distill.adapters :as adapters]
            [hive-knowledge.distill.config :as config]
            [hive-knowledge.distill.core :as core]
            [hive-knowledge.distill.ledger :as ledger]
            [hive-knowledge.distill.synthesis]
            [hive-knowledge.graph.emergence :as emergence]
            [hive-knowledge.graph.synthetic :as synth]
            [hive-knowledge.host.kg :as host-kg]
            [malli.core :as m]
            [taoensso.timbre :as log]
            [hive-knowledge.distill.catchup :as distill-catchup]))

;; =============================================================================
;; Budget state: one per process, shared by the listener and the sweep
;; =============================================================================

(defonce ^{:doc "The distill budget (see core/State)."} state (core/new-state))

;; =============================================================================
;; Ports
;; =============================================================================

(defn response-entry-id
  "Pure: the new entry id in a `memory add` handler response, or nil (an
   error envelope, unparseable text, or no id)."
  [resp]
  (when (and (map? resp) (not (:isError resp)) (string? (:text resp)))
    (let [body (try (json/read-str (:text resp) :key-fn keyword) (catch Exception _ nil))
          id   (when (map? body)
                 (or (:id body) (get-in body [:entry :id]) (get-in body [:data :id])))]
      (when (and (string? id) (seq id)) id))))

(m/=> response-entry-id [:=> [:cat :any] [:maybe :string]])

(defn add-args
  "Pure: the `memory add` handler args for an EntryDraft. The scope tag in
   the draft sets the entry's project (handle-add reads the first
   scope:project:<id> tag)."
  [draft]
  {:type     (:type draft)
   :content  (:content draft)
   :tags     (:tags draft)
   :duration (:duration draft)})

(m/=> add-args [:=> [:cat :map] :map])

(defn- write-entry!
  [draft]
  (let [add (resolve/try-resolve-sym 'hive-mcp.tools.memory.crud.write/handle-add)
        _   (when-not add (throw (ex-info "memory add handler unavailable" {})))
        id  (response-entry-id (add (add-args draft)))]
    (when id
      (doseq [member (:derived-from draft)]
        (try
          (host-kg/add-edge! {:from id :to member :relation :derived-from
                              :confidence 0.8 :source-type :inferred
                              :created-by "hive-knowledge.distill"})
          (catch Throwable t
            (log/warn "distill: derived-from edge failed" {:entry id :member member
                                                           :error (ex-message t)})))))
    id))

(defn- record!
  [synth-id {:keys [status reason entry-id at]}]
  (when-let [eid (host-kg/entid [:kg-synthetic/id synth-id])]
    (host-kg/transact!
     (cond-> [[:db/add eid :kg-synthetic/distill-status status]
              [:db/add eid :kg-synthetic/distill-at (java.util.Date. (long at))]]
       reason   (conj [:db/add eid :kg-synthetic/distill-reason reason])
       entry-id (conj [:db/add eid :kg-synthetic/distill-entry entry-id])))))

(defn ledger-store
  "The durable per-day ledger store for `cfg`: the EDN file at
   :ledger-path, else distill.ledger/default-path."
  [cfg]
  (ledger/file-store (or (:ledger-path cfg) (ledger/default-path))))

(m/=> ledger-store [:=> [:cat config/Config] ledger/LedgerStore])

(defn live-ports
  "The orchestrator's ports on the live host for distill config `cfg`. The
   per-day ledger is the durable file store, so a restart keeps the count."
  [cfg]
  {:ledger          (ledger-store cfg)
   :crystallize     (adapters/crystallizer cfg nil)
   :read-synthetic  synth/get-synthetic
   :read-synthetics synth/get-all-synthetics
   :read-entry      resolve/get-memory-entry
   :write-entry!    write-entry!
   :record!         record!
   :clock           #(System/currentTimeMillis)})

(m/=> live-ports [:=> [:cat config/Config] core/Ports])

;; =============================================================================
;; Entry points
;; =============================================================================

(defn on-synthetic-created!
  "Emergence listener: crystallize the synthetic emergence just created,
   when enabled and under the caps. Runs on the listener's future."
  ([synth-id scope] (on-synthetic-created! (config/read-config) synth-id scope))
  ([cfg synth-id _scope]
   (when (:enabled? cfg)
     (let [out (core/try-crystallize! (live-ports cfg) cfg state synth-id)]
       (when out (log/info "distill: synthetic crystallized on creation" out))
       out))))

(m/=> on-synthetic-created! [:function
                             [:=> [:cat :string [:maybe :string]] [:maybe core/Outcome]]
                             [:=> [:cat config/Config :string [:maybe :string]] [:maybe core/Outcome]]])

(defn begin-wrap!
  "Reset the per-wrap budget. The post-wrap lifecycle calls it before
   emergence so the listener and the sweep share one wrap's cap."
  []
  (swap! state core/begin-wrap)
  nil)

(m/=> begin-wrap! [:=> [:cat] :nil])

(defn post-wrap-sweep!
  "Backlog sweep for `scope` after emergence (fire-and-forget caller)."
  ([scope] (post-wrap-sweep! (config/read-config) scope))
  ([cfg scope]
   (if-not (:enabled? cfg)
     {:enabled? false}
     (let [r (core/sweep! (live-ports cfg) cfg state scope)]
       (log/info "distill: post-wrap sweep" (dissoc r :outcomes))
       r))))

(m/=> post-wrap-sweep! [:function
                        [:=> [:cat [:maybe :string]] core/SweepResult]
                        [:=> [:cat config/Config [:maybe :string]] core/SweepResult]])

(def listener-id "The emergence listener id distill registers under." ::distill)

(defn install!
  "Register the emergence listener. Idempotent. Returns what was installed."
  []
  (emergence/register-synthetic-listener! listener-id on-synthetic-created!)
  {:listener listener-id
   :block    (distill-catchup/install-block!)})

(m/=> install! [:=> [:cat] :map])
