(ns hive-knowledge.host.cloak
  "The hive.cloak addon (sealing), soft-resolved through its port
   hive-cloak.api. hive-knowledge never requires hive-cloak at load time.

   With cloak absent:
     write side  a write that asks to be sealed (sealed, hint, content_file)
                 is refused, never stored in plaintext; any other write passes
     LLM gate    allows: without cloak no enclave content can be opened, so
                 nothing private can reach a model
     consent     refuses every request (no operator channel)"
  (:require [hive-addon.host :as host]
            [hive-dsl.result :as r]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn available?
  "True when hive-cloak is on the classpath right now."
  []
  (host/available? 'hive-cloak.api/seal-deps))

;; =============================================================================
;; Write side
;; =============================================================================

(def seal-intent-keys
  "Write params that only mean something to the seal."
  [:sealed :hint :content_file])

(defn- truthy-param? [v]
  (cond
    (boolean? v) v
    (string? v)  (not (or (= "" v) (= "false" v)))
    :else        (some? v)))

(defn seal-intent?
  "True when write params ask for sealing."
  [params]
  (boolean (some #(truthy-param? (get params %)) seal-intent-keys)))

(defn- refuse-sealing
  "Params unchanged, or a refusal when they ask to be sealed."
  [_deps params]
  (if (seal-intent? params)
    (r/err :seal/cloak-absent
           {:message "sealing needs the hive.cloak addon, which is not loaded; nothing was written"})
    (r/ok params)))

(defn- prepare-each
  "batch params -> Result<params>, every operation through `prepare`."
  [deps prepare {:keys [operations] :as params}]
  (r/let-ok [ops (reduce (fn [acc [i op]]
                           (let [res (prepare deps op)]
                             (if (r/ok? res)
                               (r/ok (conj (:ok acc) (:ok res)))
                               (reduced (assoc res :index i
                                               :message (str "operation " i ": " (:message res)))))))
                         (r/ok [])
                         (map-indexed vector operations))]
    (r/ok (assoc params :operations ops))))

(host/defsoft seal-deps 'hive-cloak.api/seal-deps
  :absent (fn [] (r/ok {:cloak/absent true})))
(host/defsoft prepare-add 'hive-cloak.api/prepare-add
  :absent refuse-sealing)
(host/defsoft prepare-edit 'hive-cloak.api/prepare-edit
  :absent refuse-sealing)
(host/defsoft prepare-batch 'hive-cloak.api/prepare-batch
  :absent prepare-each)

;; =============================================================================
;; Enclave LLM gate
;; =============================================================================

(def open-permit
  "The verdict when no gate exists: allow, under no policy."
  {:decision :allow :policies [] :governing [] :enclaves []})

(def open-gate
  "A gate that allows everything, with or without cloak (tests, callers
   that decided the gate's question elsewhere)."
  ::open-gate)

(host/defsoft current-gate 'hive-cloak.api/current-gate
  :absent (constantly nil))
(host/defsoft ^:private cloak-permit 'hive-cloak.api/permit
  :absent (constantly open-permit))
(host/defsoft ^:private cloak-allowed? 'hive-cloak.api/allowed?
  :absent (constantly true))
(host/defsoft provider-of 'hive-cloak.api/provider-of
  :absent (constantly nil))
(host/defsoft entry-kid 'hive-cloak.api/entry-kid
  :absent (constantly nil))
(host/defsoft skip-reason 'hive-cloak.api/skip-reason
  :absent (constantly nil))

(defn permit
  "The gate's verdict over `entries` for `provider`:
   {:decision :allow|:skip :policies :governing :enclaves ...}."
  [gate entries provider]
  (if (= open-gate gate) open-permit (cloak-permit gate entries provider)))

(defn allowed?
  "True when the gate lets `entries` go to `provider`."
  [gate entries provider]
  (if (= open-gate gate) true (cloak-allowed? gate entries provider)))

;; =============================================================================
;; Consent
;; =============================================================================

(defn local-asker
  "An asker that needs no cloak: `ask-fn` is (fn [request] Result<:granted>)
   and `ch` the channel keyword it reports. `ask!` and `channel` answer it
   directly."
  [ch ask-fn]
  {::local true :channel ch :ask! ask-fn})

(def ^:private absent-asker
  (local-asker :deny (fn [_] (r/err :seal/denied {:message "no consent channel: the hive.cloak addon is not loaded"}))))

(host/defsoft consent-for 'hive-cloak.api/consent-for
  :absent (fn ([_] absent-asker) ([_ _] absent-asker)))
(host/defsoft deny-consent 'hive-cloak.api/deny-consent
  :absent (constantly absent-asker))
(host/defsoft ^:private cloak-ask! 'hive-cloak.api/ask!
  :absent (fn [_ _] (r/err :seal/denied {:message "no consent channel: the hive.cloak addon is not loaded"})))
(host/defsoft ^:private cloak-channel 'hive-cloak.api/channel
  :absent (constantly :deny))

(defn ask!
  "Result<:granted>, or :seal/denied when the operator did not say yes."
  [asker request]
  (if (::local asker)
    ((:ask! asker) request)
    (cloak-ask! asker request)))

(defn channel
  "The channel keyword `asker` serves."
  [asker]
  (if (::local asker)
    (:channel asker)
    (cloak-channel asker)))
