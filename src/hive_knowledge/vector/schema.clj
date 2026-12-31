;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.vector.schema
  "Value-object schemas shared by the vector/* namespaces: the result maps
   the Proximum-backed indexes answer (index/code-index/proximum-store),
   the IVectorIndex method results (persistent-store) and the Datahike
   handles the metadata store hands out.

   Every schema generates (malli.generator), so the `m/=>` contracts
   beside each defn double as test generators."
  (:require [datahike.db :as ddb]
            [datahike.db.utils :as dbu]))

;; =============================================================================
;; Indexing results
;; =============================================================================

(def IndexOk
  "A successful index call. code-index adds the derived index `:id`."
  [:map
   [:indexed [:= true]]
   [:id {:optional true} :string]])

(def IndexFailed
  "A failed index call. `:reason` is a fixed tag (embedding-failed,
   proximum-unavailable) or an exception message, which may be nil."
  [:map
   [:indexed [:= false]]
   [:reason [:maybe :string]]])

(def IndexResult
  "Answer of index-entry! / index-function! / index-file! / index-done-task!."
  [:or IndexOk IndexFailed])

(def IndexStats
  "stats of the singleton indexes (index, code-index, proximum-store)."
  [:map
   [:initialized? :boolean]
   [:indexed-count [:int {:min 0}]]
   [:dim [:int {:min 1}]]
   [:capacity [:int {:min 1}]]])

(def Score
  "1 / (1 + distance) over a non-negative distance: in (0, 1]."
  [:double {:min 0.0 :max 1.0}])

(def ScoredHit
  "A search-similar hit."
  [:map [:id :string] [:score Score]])

(def CodeHit
  "A search-code hit: the scored id plus the metadata it was indexed with."
  [:map [:id :string] [:score Score] [:meta :map]])

(def DistanceHit
  "A raw nearest-neighbour hit, distance ascending is nearer."
  [:map [:id :string] [:distance [:double {:min 0.0}]]])

(def ErrorMessage
  "An exception message, nil when the exception carried none."
  [:maybe :string])

(def IndexHandle
  "The Proximum HNSW index a singleton holds (an immutable map-like record),
   nil while Proximum is unavailable."
  [:maybe :map])

(def ReindexResult
  "Answer of a rebuild: the count indexed, plus `:error` when it failed."
  [:map
   [:reindexed [:int {:min 0}]]
   [:error {:optional true} ErrorMessage]])

;; =============================================================================
;; IVectorIndex method results (persistent-store)
;; =============================================================================

(def InsertResult
  "insert! answer."
  [:or
   [:map [:inserted [:= true]]]
   [:map [:inserted [:= false]] [:reason ErrorMessage]]])

(def DeleteResult
  "delete-vec! answer."
  [:or
   [:map [:deleted [:= true]]]
   [:map [:deleted [:= false]] [:reason ErrorMessage]]])

(def FlushResult
  "flush-index! answer. `:note` when the backend has no sync!."
  [:or
   [:map [:flushed [:= true]] [:note {:optional true} :string]]
   [:map [:flushed [:= false]] [:reason ErrorMessage]]])

(def IndexBackendStats
  "index-stats answer. `:count` is the insert/delete tally, which goes below
   zero after deleting absent ids (see persistent-store delete-vec!)."
  [:map
   [:initialized? :boolean]
   [:count :int]
   [:dim [:int {:min 1}]]
   [:capacity [:int {:min 1}]]
   [:backend [:enum :file :memory :unknown]]])

;; =============================================================================
;; Datahike handles (metadata-store)
;; =============================================================================

(def Conn
  "A derefable Datahike connection. Generates as an atom, which satisfies the
   same predicate; the store itself only ever hands out real connections."
  [:fn {:error/message "should be a derefable store connection"
        :gen/schema    :nil
        :gen/fmap      (fn [_] (atom {}))}
   #(instance? clojure.lang.IDeref %)])

(def Db
  "A Datahike database value (current, history or as-of)."
  [:fn {:error/message "should be a Datahike database value"
        :gen/schema    :nil
        :gen/fmap      (fn [_] (ddb/empty-db))}
   dbu/db?])

(def TxReport
  "A Datahike transaction report."
  [:map [:db-before Db] [:db-after Db] [:tx-data [:sequential :any]]])

(def TxData
  "Transaction data: entity maps and [op e a v] vectors."
  [:sequential [:or :map [:vector :any]]])

(def EntryId
  "A memory-entry id (timestamped string)."
  :string)
