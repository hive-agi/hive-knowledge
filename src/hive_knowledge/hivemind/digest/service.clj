(ns hive-knowledge.hivemind.digest.service
  "Application layer: the HIVEMIND digest as one service value.

   `DigestService` holds its ports (config, digester source, memo, scheduler,
   clock) and one atom over the pure ledger. It implements the inbound ports:

     IRowTransform  the host's :hivemind.rows/* transform. A read runs as a
                    CPPB flow: collect the rows and the settings, promote them
                    through the stage-1 fold and the digest plan (pure), and
                    apply the plan at one boundary, the only place this read
                    path touches the memo, the ledger or the scheduler. A tool
                    response never waits on a model call: a digest that is
                    not memoised is scheduled, and the row ships as stage 1
                    left it.
     IDigestOutbox  finished digests parked for a caller, each handed out
                    once, for the :block/hivemind-digest emitter.
     ILifecycle     shut the scheduler down and forget pending work.

   A background job belongs to the scheduler it was scheduled on: once that
   scheduler is shut down the job stops before paying for a model call, and
   it never writes to a ledger a newer service owns."
  (:require [clojure.string :as str]
            [hive-cppb.core :refer [defboundary defcollector defpipeline defpromoter]]
            [hive-dsl.result :as r]
            [hive-knowledge.hivemind.digest :as digest]
            [hive-knowledge.hivemind.digest.adapters :as adapters]
            [hive-knowledge.hivemind.digest.ledger :as ledger]
            [hive-knowledge.hivemind.digest.adapters.llm :as model]
            [hive-knowledge.hivemind.digest.ports :as ports]
            [malli.core :as m]
            [taoensso.timbre :as log]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def max-digest-chars
  "A finished digest is clipped to this many characters."
  600)

;; ---------------------------------------------------------------------------
;; Pure: who is reading, and what a digest is keyed by

(defn reader->caller
  "The caller id a piggyback reader id was built from. The host derives the
   reader as `caller` or `caller-<project-id>`. Only a fallback: the host
   passes the caller itself as read-ctx :session-id."
  [reader project-id]
  (let [reader (some-> reader str)
        suffix (when-not (str/blank? (str project-id)) (str "-" project-id))]
    (cond
      (str/blank? reader) "coordinator"
      (and suffix (str/ends-with? reader suffix) (> (count reader) (count suffix)))
      (subs reader 0 (- (count reader) (count suffix)))
      :else reader)))

(m/=> reader->caller [:=> [:cat :any :any] :string])

(defn caller-of
  "The caller a read-ctx belongs to: its :session-id, else the reader id
   without its project suffix."
  [{:keys [session-id reader project-id]}]
  (or (not-empty (str (or session-id "")))
      (reader->caller reader project-id)))

(m/=> caller-of [:=> [:cat :map] :string])

(defn digest-key
  "Memo and single-flight key: the ling, its terminal row's :ts and a hash of
   the messages the digest summarises."
  [agent-id terminal-ts texts]
  [agent-id terminal-ts (hash (vec texts))])

(m/=> digest-key [:=> [:cat :any :any [:sequential :any]] [:tuple :any :any :int]])

(defn- clip-digest [max-words text]
  (let [t (some->> text str str/trim not-empty (digest/clip-words max-words) :text)]
    (if (and t (> (count t) max-digest-chars))
      (str (subs t 0 (dec max-digest-chars)) "…")
      t)))

;; ---------------------------------------------------------------------------
;; CPPB: collect, promote, pipeline (pure)

(defcollector collect-rows
  "The rows the host handed over, as a vector."
  [{:keys [rows]}]
  (r/ok (vec rows)))

(defcollector collect-settings
  "Stage options from the addon config, defaults filled in."
  [{:keys [cfg]}]
  (r/ok (digest/settings cfg)))

(defpromoter promote-coalesce
  "Stage 1: fold each ling's lifecycle rows into its terminal row, shorten
   errors, clip long messages."
  [{:keys [collect-rows collect-settings] :as acc}]
  (r/ok (assoc acc :rows (digest/coalesce-rows collect-settings collect-rows))))

(defpromoter promote-plan
  "Which rows want a model digest: index -> {:key :agent-id :texts :since}."
  [{:keys [rows collect-settings] :as acc}]
  (let [max-words (:max-words collect-settings)]
    (r/ok (assoc acc :plan
                 (into {}
                       (keep-indexed
                        (fn [i row]
                          (when (digest/needs-model? max-words row)
                            [i {:key (digest-key (:a row) (digest/terminal-ts row) (digest/texts row))
                                :agent-id (:a row)
                                :texts (digest/texts row)
                                :since (digest/since row)}])))
                       rows)))))

(defpipeline plan-read [seed]
  :doc "A read's rows and config, promoted to stage-1 rows plus a digest plan."
  :collectors [collect-rows collect-settings]
  :promoters [promote-coalesce promote-plan])

;; ---------------------------------------------------------------------------
;; Background job

(defn- run-job
  "Digest one planned row on `svc`'s scheduler and settle it in the ledger.
   Stops before the model call once the scheduler is shut down."
  [{:keys [config digesters memo scheduler clock ledger]} {:keys [key agent-id texts]} settings]
  (let [cfg (ports/current-config config)
        text (r/rescue nil
               (when (ports/open? scheduler)
                 (when-let [d (ports/digester-for digesters cfg)]
                   (when (ports/open? scheduler)
                     (clip-digest (:max-words settings)
                                  (ports/call-within scheduler (:timeout-ms settings)
                                                     #(ports/digest-terminal d agent-id texts
                                                                             (:max-words settings))))))))]
    (when (ports/open? scheduler)
      (if text
        (do (ports/remember! memo key text)
            (swap! ledger ledger/settle key agent-id text (ports/now-ms clock)))
        (swap! ledger ledger/abandon key)))))

;; ---------------------------------------------------------------------------
;; Boundary (the read path's only effects)

(defn- apply-plan-row
  [{:keys [memo scheduler clock ledger digesters] :as svc} cfg settings waiter row job]
  (if-not job
    row
    (if-let [d (ports/recall memo (:key job))]
      (digest/with-digest row d)
      (do (when (ports/available? digesters cfg)
            (let [w (assoc waiter :since (:since job))
                  outcome (volatile! nil)]
              (swap! ledger (fn [l]
                              (let [[l' o] (ledger/admit l (:key job) w (ports/now-ms clock))]
                                (vreset! outcome o)
                                l')))
              (when (= :new @outcome)
                (when (= :rejected (ports/schedule! scheduler #(run-job svc job settings)))
                  (swap! ledger ledger/abandon (:key job))))))
          row))))

(defboundary deliver-read [result svc cfg read-ctx rows]
  :doc "Apply a planned read: memoised digests now, the rest scheduled.
        Answers the finalised rows, or `rows` unchanged when planning failed."
  :on-success (let [{:keys [rows plan collect-settings]} value
                    waiter (ledger/->Waiter (caller-of read-ctx) (:project-id read-ctx) nil)]
                (into []
                      (map-indexed (fn [i row]
                                     (digest/finalize
                                      (apply-plan-row svc cfg collect-settings waiter row (get plan i)))))
                      rows))
  :on-failure (do (log/debug "hivemind digest: planning failed; rows pass unchanged" error)
                  rows))

;; ---------------------------------------------------------------------------
;; The service

(defrecord DigestService [config digesters memo scheduler clock ledger]
  ports/IRowTransform
  (transform-rows [this rows read-ctx]
    (r/rescue rows
      (let [cfg (ports/current-config config)]
        (deliver-read (plan-read {:rows rows :cfg cfg}) this cfg read-ctx rows))))

  ports/IDigestOutbox
  (take-digests [_ caller n max-chars]
    (r/rescue nil
      (let [now (ports/now-ms clock)
            out (volatile! nil)]
        (swap! ledger (fn [l]
                        (let [[l' entries] (ledger/take-for l caller n max-chars now)]
                          (vreset! out entries)
                          l')))
        @out)))

  ports/ILifecycle
  (stop! [_]
    (ports/shutdown! scheduler)
    (reset! ledger (ledger/empty-ledger (:limits @ledger)))
    nil))

(defn pending-count [^DigestService svc]
  (ledger/pending-count @(:ledger svc)))

(m/=> pending-count [:=> [:cat :any] nat-int?])

(defn digest-service
  "A DigestService. Every port has a production default; pass any of
   :config :digesters :memo :scheduler :clock to replace it, and :limits
   (ledger limits) or :scheduler-opts (adapters/pool-scheduler opts) to size
   the defaults."
  [{:keys [config digesters memo scheduler clock limits scheduler-opts config-path]}]
  (let [clock (or clock (adapters/->SystemClock))]
    (->DigestService (or config (adapters/->HostConfig config-path))
                     (or digesters (model/digester-source clock))
                     (or memo (adapters/bounded-memo))
                     (or scheduler (adapters/pool-scheduler scheduler-opts))
                     clock
                     (atom (ledger/empty-ledger limits)))))

(m/=> digest-service [:=> [:cat [:maybe :map]] :map])
