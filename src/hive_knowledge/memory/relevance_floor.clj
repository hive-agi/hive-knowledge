;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.memory.relevance-floor
  "Calibrated relevance floors for semantic memory search.

   A nearest-neighbor search always returns k rows, however unrelated the
   query. Measured on the live store: a nonsense query and an on-topic query
   both fill the result list, and the unrelated one lands only a few hundredths
   of cosine distance behind the weakest on-topic hit. The spread between
   'related' and 'unrelated' is a property of the embedding model, the vector
   backend and the text serializer, so no single constant is right. This
   namespace keeps the calibration as DATA and applies it as a pure filter.

   Distance convention: lower is closer (cosine distance, as the vector stores
   report it). A floor is the largest distance a hit may have and still count
   as relevant. A hit with no numeric :distance carries no vector evidence and
   is never dropped here.

   Calibration profile: {:model :backend :serializer}, each a string or nil.
   A calibration table maps a profile PREFIX vector to a floor:

     {[\"nomic-embed-text\" \"qdrant\" \"title+content\"] 0.55
      [\"nomic-embed-text\" \"qdrant\"]                  0.58
      [\"nomic-embed-text\"]                             0.60}

   The most specific matching prefix wins. No match means NO floor: an
   uncalibrated combination keeps every hit rather than guessing a number.
   Shipping a default for a model nobody measured would silently hide good
   memories, which is worse than the noise this removes.

   Resolution order for the effective floor:
     per-call override  >  table lookup by active profile  >  none.

   CPPB: everything here is pure and takes the table and profile as data. The
   only impure seam is `config-table` / `config-profile`, which read the host
   config and are injectable. The caller (smart-search) applies the floor
   BEFORE tag and KG enrichment so a weak vector hit can neither seed KG
   expansion nor occupy a slot in the caller's limit."
  (:require [hive-dsl.result :as r]
            [malli.core :as m]))

;; A hit from the vector store: a map that may carry a numeric :distance.
(def ^:private Hit [:map])
;; A calibration profile: {:model :backend :serializer}, each string or nil.
(def ^:private Profile [:map])
;; A calibration table: prefix-vector -> floor.
(def ^:private FloorTable [:map-of [:vector [:maybe :string]] :any])

(defn valid-floor?
  "True for a usable floor: a finite, non-negative number."
  [x]
  (and (number? x)
       (not (Double/isNaN (double x)))
       (not (Double/isInfinite (double x)))
       (not (neg? x))))

(m/=> valid-floor? [:=> [:cat :any] :boolean])

(defn coerce-floor
  "A floor from an MCP argument or config value: numbers pass through,
   numeric strings are parsed, anything else (nil, blank, junk, negative)
   is nil, meaning 'no floor'."
  [x]
  (let [v (cond
            (number? x) x
            (string? x) (try (Double/parseDouble ^String x)
                             (catch NumberFormatException _ nil))
            :else       nil)]
    (when (valid-floor? v) (double v))))

(m/=> coerce-floor [:=> [:cat :any] [:maybe :double]])

(defn profile-prefixes
  "The table keys that can match PROFILE, most specific first. A nil
   component ends the chain: [model backend nil] only tries [model backend]
   and [model], never a key with a hole in it."
  [{:keys [model backend serializer]}]
  (let [parts (vec (take-while some? [model backend serializer]))]
    (mapv #(subvec parts 0 %) (range (count parts) 0 -1))))

(m/=> profile-prefixes [:=> [:cat Profile] [:vector [:vector :string]]])

(defn table-floor
  "The calibrated floor for PROFILE in TABLE, or nil when the combination
   is uncalibrated. Invalid floors in the table are skipped, not trusted."
  [table profile]
  (some (fn [k]
          (some-> (get table k) coerce-floor))
        (profile-prefixes profile)))

(m/=> table-floor [:=> [:cat FloorTable Profile] [:maybe :double]])

(defn resolve-floor
  "The effective floor: a valid per-call OVERRIDE wins, then the TABLE entry
   for PROFILE, then nil (no floor). Returns a double or nil."
  [{:keys [table profile override]}]
  (or (coerce-floor override)
      (table-floor table profile)))

(m/=> resolve-floor [:=> [:cat [:map]] [:maybe :double]])

(defn within-floor?
  "True when HIT may stay: no floor, no numeric distance, or distance at or
   under the floor."
  [floor hit]
  (let [d (:distance hit)]
    (or (nil? floor)
        (not (number? d))
        (<= (double d) (double floor)))))

(m/=> within-floor? [:=> [:cat [:maybe :double] Hit] :boolean])

(defn apply-floor
  "Split RESULTS by FLOOR, keeping order. Returns
   {:kept [...] :dropped [...] :floor floor}. A nil floor keeps everything.
   The caller's limit is untouched: fewer rows than the limit is the
   intended outcome for an unrelated query."
  [floor results]
  (let [results (vec results)]
    (if (nil? floor)
      {:kept results :dropped [] :floor nil}
      (let [{kept true dropped false} (group-by #(boolean (within-floor? floor %))
                                                results)]
        {:kept (vec kept) :dropped (vec dropped) :floor floor}))))

(m/=> apply-floor [:=> [:cat [:maybe :double] [:sequential :map]]
                   [:map [:kept [:vector :map]] [:dropped [:vector :map]] [:floor [:maybe :double]]]])

;; =============================================================================
;; Host config seam (impure, injectable)
;; =============================================================================

(defn- config-value
  "Read DOTTED-KEY from the hive-mcp config, nil when the host is absent."
  [dotted-key]
  (r/guard Exception nil
           (when-let [get-val (requiring-resolve 'hive-mcp.config.core/get-config-value)]
             (get-val dotted-key))))

(defn config-table
  "Calibration table from `services.smart-search.relevance-floors`, or {}.
   Only map values with vector keys are accepted."
  ([] (config-table config-value))
  ([read-fn]
   (let [t (read-fn "services.smart-search.relevance-floors")]
     (if (map? t)
       (into {} (filter (fn [[k _]] (vector? k))) t)
       {}))))

(m/=> config-table [:function
                    [:=> [:cat] :map]
                    [:=> [:cat ifn?] :map]])

(defn config-profile
  "Active calibration profile from `services.smart-search.relevance-profile`
   ({:model :backend :serializer}), or {} when unset."
  ([] (config-profile config-value))
  ([read-fn]
   (let [p (read-fn "services.smart-search.relevance-profile")]
     (if (map? p)
       (into {} (keep (fn [k] (when-let [v (get p k)] [k (str v)])))
             [:model :backend :serializer])
       {}))))

(m/=> config-profile [:function
                      [:=> [:cat] :map]
                      [:=> [:cat ifn?] :map]])

(defn floor-vanilla
  "Apply the calibrated relevance floor to the vanilla vector hits of one
   :memory/search call, BEFORE any tag or KG enrichment sees them, so a weak
   nearest-neighbor match can neither seed KG expansion nor occupy a slot in
   the caller's limit.

   The floor is the per-call `max_distance` MCP arg when valid, else the
   calibration-table entry for the configured model/backend/serializer
   profile, else none (every hit kept). `opts` may inject :table and
   :profile for tests; by default they come from the host config.

   Returns {:kept [...] :dropped [...] :floor <double or nil>}.
   Never throws: any failure keeps every hit."
  ([params vanilla]
   (floor-vanilla params vanilla {}))
  ([params vanilla {:keys [table profile]}]
   (try
     (apply-floor
      (resolve-floor
       {:table    (or table (config-table))
        :profile  (or profile (config-profile))
        :override (when (some? params)
                    (some-> (some #(find params %)
                                  [:max_distance :max-distance "max_distance"])
                            val))})
      vanilla)
     (catch Exception _
       {:kept (vec vanilla) :dropped [] :floor nil}))))

(m/=> floor-vanilla [:function
                     [:=> [:cat [:maybe :map] [:sequential :map]]
                      [:map [:kept [:vector :map]] [:dropped [:vector :map]] [:floor [:maybe :double]]]]
                     [:=> [:cat [:maybe :map] [:sequential :map] :map]
                      [:map [:kept [:vector :map]] [:dropped [:vector :map]] [:floor [:maybe :double]]]]])
