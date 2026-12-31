;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.catchup.enrichment-cache
  "Memoizes the catchup enrichment blocks per (project-id, input fingerprint).

   Backed by hive-cache's :memory domain:
     - TTL from the resolved cache config (`hive-cache.config`, :memory :ttl-ms)
     - concurrent computes for one key collapse through
       `hive-cache.core/with-single-flight`
     - every memory write on the hive.events bus (:memory/added,
       :memory/edited, :memory/deleted) bumps the :memory corpus version
       through `hive-cache.events`, which retires every key built before it.

   The fingerprint digests the entry ids the enrichment reads, so sessions
   fed the same catchup bundle share one KG traversal and one LLM synthesis."
  (:require [hive-cache.atom-impl :as ai]
            [hive-cache.config :as cache-config]
            [hive-cache.core :as cache-core]
            [hive-cache.digest :as digest]
            [hive-cache.events :as cache-events]
            [hive-cache.protocol :as p]
            [hive-dsl.adt :as adt]
            [hive-dsl.result :refer [rescue]]
            [malli.core :as m]))

(def input-keys
  "Params keys whose entry ids form the fingerprint."
  [:decisions :decisions-raw :conventions :conventions-raw
   :sessions :sessions-raw :axioms :principles
   :priority-principles :priority-conventions])

(def ^:private default-ttl-ms 300000)

(defn fingerprint
  "Deterministic digest of the project-id and the entry ids under
   `input-keys` in `params`. Insensitive to entry order."
  [params]
  (digest/args->digest
   (into {:project-id (str (:project-id params))}
         (map (fn [k] [k (vec (sort (keep :id (get params k))))]))
         input-keys)))

(defn ttl-ms
  "TTL for an enrichment entry: the :memory domain TTL of the resolved cache
   config, `default-ttl-ms` when the config cannot be read."
  []
  (or (rescue nil (:ttl-ms (cache-config/get-domain-config :memory)))
      default-ttl-ms))

(defn cache-key
  "hive-cache :memory key for `op` over fingerprint `fp` in `project-id`,
   stamped with the current :memory corpus version."
  [op project-id fp]
  (p/cache-key :cache-key/memory
               {:op              (str op)
                :args-digest     (str fp)
                :scope           (str (or project-id "global"))
                :corpus-version  (cache-events/current-corpus-version :memory)
                :embedding-model "catchup"}))

(defn- hit-value
  "[value] when `lookup` is a fresh hit, else nil."
  [lookup]
  (when (= :cache-lookup/hit (adt/adt-variant lookup))
    [(get-in lookup [:entry :value])]))

(defn through
  "The value cached under [op project-id fp], else `(compute-fn)` run once
   under single-flight and stored when non-nil. Returns the value."
  [op project-id fp compute-fn]
  (let [cache (ai/default-impl)
        k     (cache-key op project-id fp)]
    (if-let [[v] (hit-value (p/lookup cache k))]
      v
      (cache-core/with-single-flight k
        (fn []
          (if-let [[v] (hit-value (p/lookup cache k))]
            v
            (let [v (compute-fn)]
              (when (some? v)
                (p/store cache k v (ttl-ms)))
              v)))))))

(defn stats
  "hive-cache stats for the default impl (all domains)."
  []
  (p/stats (ai/default-impl)))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private IdEntries
  [:maybe [:sequential {:gen/max 3}
           [:map [:id {:optional true} [:string {:gen/elements ["a" "b" "c"]}]]]]])

(def Params
  "Catchup params as the fingerprint reads them: project-id plus the entry
   seqs under `input-keys`. Open map."
  (into [:map [:project-id {:optional true} [:maybe :string]]]
        (map (fn [k] [k {:optional true} IdEntries]))
        input-keys))

(def ^:private Fingerprint [:string {:min 1}])

(def MemoryCacheKey
  "The hive-cache :memory key `cache-key` builds."
  [:map
   [:adt/variant [:= :cache-key/memory]]
   [:op :string]
   [:args-digest :string]
   [:scope :string]
   [:corpus-version :string]
   [:embedding-model [:= "catchup"]]])

(m/=> fingerprint [:=> [:cat Params] Fingerprint])
(m/=> ttl-ms [:=> [:cat] pos-int?])
(m/=> cache-key [:=> [:cat :string [:maybe :string] :string] MemoryCacheKey])
(m/=> stats [:=> [:cat] :map])
