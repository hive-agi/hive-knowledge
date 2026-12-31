;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.vector.embed-gate
  "Heap-safe admission for embedder BATCH calls (P3.3, an earlier bug report).

   Every batch embed in hive-knowledge (vector.index/reindex-all!,
   vector.code-index/reindex-project!, vector.proximum-store/
   reindex-from-datahike!) runs its embedder through
   `hive-weave.broker/submit` on the per-JVM broker
   (`hive-knowledge.broker/broker`), one chunk at a time.

   Cost model (bytes, then converted to the broker gate's unit, MiB):
     N x dim x 4                     float32 vectors the batch materialises
     + sum(56 + 2 x |text|)          per-string overhead: String/array headers
                                     plus UTF-16 chars of the input text

   Failure policy: a broker rejection is RETURNED, never retried here.
     :broker/heap-critical - heap saturated; retrying would compound pressure.
     :budget/timeout       - gate full past :timeout-ms; caller backs off.
   Both are logged and handed up as hive-dsl Results; the caller decides."
  (:require [hive-dsl.result :as r]
            [hive-knowledge.broker :as kb]
            [hive-weave.broker :as weave]
            [malli.core :as m]
            [taoensso.timbre :as log]))

;; =============================================================================
;; Cost model (pure)
;; =============================================================================

(def default-dim
  "Embedding dimension the hive-knowledge HNSW indexes are built with."
  384)

(def default-chunk-size
  "Texts per broker submission. Bounds the float payload of one admission to
   128 x 384 x 4 = 196608 bytes plus string overhead."
  128)

(def default-timeout-ms
  "Admission timeout for one chunk."
  30000)

(def per-string-overhead-bytes
  "Fixed bytes per text: String + backing array + float[] headers (approx.)."
  56)

(def ^:private bytes-per-mib 1048576)

(defn estimate-bytes
  "Pure: peak payload bytes for embedding `texts` at `dim`:
   N x dim x 4 + sum(per-string-overhead + 2 x |text|)."
  [texts dim]
  (let [n (count texts)]
    (+ (* n (long dim) 4)
       (reduce (fn [acc t] (+ acc per-string-overhead-bytes (* 2 (count (str t)))))
               0
               texts))))

(defn bytes->cost
  "Pure: bytes -> broker gate units (MiB, the unit hive-knowledge.broker.config
   configures). Rounded up, never below 1 so every batch takes a permit."
  [nbytes]
  (max 1 (long (Math/ceil (/ (double nbytes) bytes-per-mib)))))

;; =============================================================================
;; Gated embed
;; =============================================================================

(defn- log-reject! [res n]
  (log/warn "embed batch rejected by broker" {:error (:error res) :texts n
                                              :retry-after-ms (:retry-after-ms res)})
  res)

(defn embed-batch
  "Embed `texts` with `embed-fn` (text -> vector or nil) under the broker.

   Opts: :broker (default the per-JVM `hive-knowledge.broker/broker`),
         :dim (default 384), :timeout-ms (default 30000).

   Returns Result<[embedding-or-nil ...]> aligned with `texts`. Broker errors
   (:broker/heap-critical, :budget/timeout, :budget/over-capacity,
   :budget/execution-failed) come back as the Result unchanged and are NOT
   retried. Under :broker/heap-critical `embed-fn` is never invoked."
  ([texts embed-fn] (embed-batch texts embed-fn {}))
  ([texts embed-fn {:keys [broker dim timeout-ms]
                    :or   {dim default-dim timeout-ms default-timeout-ms}}]
   (let [texts (vec texts)]
     (if (empty? texts)
       (r/ok [])
       (let [b    (or broker (kb/broker))
             cost (bytes->cost (estimate-bytes texts dim))
             res  (weave/submit b {:cost       cost
                                   :timeout-ms timeout-ms
                                   :thunk      #(mapv embed-fn texts)})]
         (if (r/ok? res) res (log-reject! res (count texts))))))))

(defn index-chunked!
  "Batch-index `items` chunk by chunk, each chunk's embeds admitted by the
   broker via `embed-batch`.

   Opts (required): :->text (item -> text), :embed-fn (text -> embedding),
                    :index! (item embedding -> truthy when indexed).
   Opts (optional): :broker :dim :timeout-ms (see `embed-batch`),
                    :chunk-size (default 128).

   Returns Result<{:indexed n}>. On the first broker rejection it stops and
   returns that error with :indexed n (entries indexed before it) attached;
   nothing is retried."
  [items {:keys [->text embed-fn index! chunk-size]
          :or   {chunk-size default-chunk-size}
          :as   opts}]
  (let [gate-opts (select-keys opts [:broker :dim :timeout-ms])]
    (loop [chunks (partition-all chunk-size items)
           n      0]
      (if-let [chunk (first chunks)]
        (let [res (embed-batch (map ->text chunk) embed-fn gate-opts)]
          (if (r/ok? res)
            (recur (rest chunks)
                   (+ n (count (filter identity
                                       (map (fn [item emb] (and emb (index! item emb)))
                                            chunk (:ok res))))))
            (assoc res :indexed n)))
        (r/ok {:indexed n})))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private Port
  [:fn {:gen/return identity :error/message "should be callable"} ifn?])

(def ^:private GateOpts
  [:map
   [:broker {:optional true} :any]
   [:dim {:optional true} pos-int?]
   [:timeout-ms {:optional true} nat-int?]])

(def ^:private ResultMap
  [:or [:map [:ok :any]] [:map [:error :keyword]]])

(m/=> estimate-bytes [:=> [:cat [:sequential :any] pos-int?] nat-int?])
(m/=> bytes->cost [:=> [:cat nat-int?] pos-int?])
(m/=> embed-batch [:function
                   [:=> [:cat [:sequential :any] Port] ResultMap]
                   [:=> [:cat [:sequential :any] Port [:maybe GateOpts]] ResultMap]])
(m/=> index-chunked! [:=> [:cat [:sequential :any]
                           [:map [:->text Port] [:embed-fn Port] [:index! Port]
                            [:chunk-size {:optional true} pos-int?]]]
                      ResultMap])
