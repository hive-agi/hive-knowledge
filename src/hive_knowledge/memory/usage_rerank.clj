;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.memory.usage-rerank
  "Opt-in usage / usefulness / recency factor for the memory search rerank.

   The smart-search merge (hive-knowledge.memory.smart-search) ranks by
   relevance alone: vector order, tag-overlap boost, then KG expansion. The
   store already records what that ranking ignores — `:helpful-count`,
   `:unhelpful-count`, `:access-count` and `:created` — and this namespace
   turns those into a multiplicative factor over the existing relevance.

     score = relevance(rank) * usefulness^w-usefulness
                            * access^w-access
                            * recency^w-recency

   Each factor is NEUTRAL at 1.0 when its evidence is absent, so an entry the
   store knows nothing about keeps exactly the relevance-only position:

     usefulness — Beta(alpha + helpful, beta + unhelpful) posterior mean,
                  mapped to [range-0 range-1] (default [0.5 1.5], so a flat
                  prior sits at 1.0). Monotone in helpful, antitone in
                  unhelpful.
     access     — 1 + access-scale * ln(1 + access-count), capped.
     recency    — 0.5^(age-days / half-life(type)). Half-lives are per type;
                  the no-decay types (axioms, conventions by default) never
                  decay, and a type with no half-life does not decay either.
                  An entry with no parseable `:created` is neutral.

   Band under the default weights: the factor is at most
   1.5 * 1.5^0.5 ≈ 1.837 (usefulness ceiling 1.5 times the access cap 1.5)
   and has no positive floor — a long-unhelpful, ancient note approaches 0.
   The golden query set (test/golden/memory/usage-rerank-query-set.edn)
   exercises 0.090–1.769.

   Everything here is pure: the caller passes the attributes, the config and
   the clock. The two impure seams — `config` (weights from the host config)
   and `rerank-opts` (flag + config + clock in one map) — are injectable and
   never throw.

   `rerank-opts` is the policy seam: with the flag OFF (the default) it
   resolves the flag and nothing else — no config read, no clock — and
   `rerank-if-enabled` returns the input vector itself, same objects, same
   order, so the off path is provably a no-op.

   Timestamps: the store's `:created` is a ZonedDateTime printed with its
   zone id, e.g. `2026-01-14T16:04:46.801358924-03:00[America/Sao_Paulo]`.
   `epoch-ms` parses that, the plain offset and instant forms, and accepts
   ZonedDateTime, OffsetDateTime, LocalDateTime, LocalDate, Instant and
   java.util.Date objects, because the store layer may hand either the
   printed string or the parsed value.

   Config is normalised and validated at load: keys under `:half-lives` and
   the members of `:no-decay-types` are coerced to strings, so an operator
   writing `{:half-lives {:note 180} :no-decay-types #{:axiom :convention}}`
   gets the same behaviour as the string spelling (getting this wrong would
   silently restore axiom decay). A config that fails the schema falls back
   to the defaults rather than producing NaN."
  (:require [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-dsl.result :as r]
            [malli.core :as m]))

;; =============================================================================
;; Numeric predicates (finite — NaN and Infinity are never a valid weight)
;; =============================================================================

(defn- finite-number?
  [x]
  (and (number? x)
       (let [d (double x)]
         (and (not (Double/isNaN d)) (not (Double/isInfinite d))))))

(m/=> finite-number? [:=> [:cat :any] :boolean])

(defn- non-neg-finite? [x] (and (finite-number? x) (>= (double x) 0.0)))
(defn- pos-finite? [x] (and (finite-number? x) (> (double x) 0.0)))

(m/=> non-neg-finite? [:=> [:cat :any] :boolean])
(m/=> pos-finite? [:=> [:cat :any] :boolean])

;; =============================================================================
;; Config
;; =============================================================================

(def default-config
  "Weights and priors for the usage factor. Override from the hive-mcp config
   file under `services.smart-search.rerank-usage` (a map; nested :weights and
   :usefulness-prior merge over these defaults). Keys may be keywords or
   strings — they are normalised at load."
  {:half-lives        {"note" 180.0
                       "decision" 365.0
                       "principle" 365.0
                       "knowledge" 365.0}
   :default-half-life 180.0
   :no-decay-types    #{"axiom" "convention"}
   ;; Weights chosen so the factor spans (0, 1.837]: enough to break a close
   ;; call (rank 2 needs 1.5x to pass rank 1) and never enough to let a tail
   ;; hit outrank a clear leader (rank 3 needs 2.0x over rank 0).
   :weights           {:usefulness 1.0
                       :access 0.5
                       :recency 0.5}
   :usefulness-prior  {:alpha 1.0 :beta 1.0}
   :usefulness-range  [0.5 1.5]
   :access-scale      0.1
   :access-cap        1.5})

;; malli takes a schema, so a predicate is wrapped in [:fn ...] (a bare fn
;; inside :map-of or :tuple is not a valid schema).
(def ^:private NonNegFinite [:fn {:error/message "a finite number >= 0"} non-neg-finite?])
(def ^:private PosFinite    [:fn {:error/message "a finite number > 0"} pos-finite?])

(def ^:private prior-schema
  "alpha and beta are non-negative AND must not both be zero: a Beta(0,0)
   posterior is 0/0 for an entry with no feedback."
  [:and
   [:map
    [:alpha NonNegFinite]
    [:beta NonNegFinite]]
   [:fn {:error/message "alpha + beta must be positive"}
    (fn [{:keys [alpha beta]}] (pos? (+ (double alpha) (double beta))))]])

(def ^:private range-schema
  "A usefulness range [lo hi] with lo <= hi; both finite and non-negative."
  [:and
   [:tuple NonNegFinite NonNegFinite]
   [:fn {:error/message "usefulness-range must satisfy lo <= hi"}
    (fn [[lo hi]] (<= (double lo) (double hi)))]])

(def config-schema
  "The validated shape of a resolved rerank config. A config that fails this
   is rejected at load and the defaults are used instead."
  [:map
   [:half-lives [:map-of :string PosFinite]]
   [:default-half-life PosFinite]
   [:no-decay-types [:set :string]]
   [:weights [:map
              [:usefulness NonNegFinite]
              [:access NonNegFinite]
              [:recency NonNegFinite]]]
   [:usefulness-prior prior-schema]
   [:usefulness-range range-schema]
   [:access-scale NonNegFinite]
   [:access-cap NonNegFinite]])

(defn valid-config?
  "True when CFG is a usable rerank config (schema-valid)."
  [cfg]
  (boolean (m/validate config-schema cfg)))

(m/=> valid-config? [:=> [:cat :any] :boolean])

(defn- kw->str
  "A type name as a string, whatever spelling the operator or the store used."
  [x]
  (cond
    (string? x)  x
    (keyword? x) (name x)
    (symbol? x)  (name x)
    (nil? x)     nil
    :else        (str x)))

(defn normalize-config
  "Coerce the spellings a human writes into the ones the factors read:
   `:half-lives` keys and `:no-decay-types` members become strings, so
   `{:half-lives {:note 180} :no-decay-types #{:axiom :convention}}` behaves
   exactly like the string spelling. Idempotent; never throws."
  [cfg]
  (cond-> (or cfg default-config)
    (map? (:half-lives cfg))
    (assoc :half-lives
           (into {} (map (fn [[k v]] [(kw->str k) v])) (:half-lives cfg)))

    (coll? (:no-decay-types cfg))
    (assoc :no-decay-types
           (into #{} (map kw->str) (:no-decay-types cfg)))))

(m/=> normalize-config [:=> [:cat :any] :map])

(defn- clean-map
  "A map with nil values removed; {} for a non-map."
  [x]
  (if (map? x) (into {} (filter (fn [[_ v]] (some? v)) x)) {}))

(defn- deep-merge-config
  "Overlay a partial config over the defaults, one level deep for the nested
   maps."
  [base over]
  (let [over (clean-map over)]
    (cond-> (merge base over)
      (map? (:weights over))
      (assoc :weights (merge (:weights base) (clean-map (:weights over))))

      (map? (:usefulness-prior over))
      (assoc :usefulness-prior (merge (:usefulness-prior base)
                                      (clean-map (:usefulness-prior over)))))))

(m/=> deep-merge-config [:=> [:cat :map [:maybe :map]] :map])

(defn resolve-config
  "Pure: overlay OVER on the defaults, normalise the spellings and validate.
   An overlay that fails the schema is rejected — the defaults are returned
   instead, because a weight that produces NaN must never reach a ranking.
   A :weights overlay with no :usefulness-prior keeps the default prior, so
   an operator cannot accidentally zero alpha and beta together."
  [over]
  (let [merged (normalize-config (deep-merge-config default-config over))]
    (if (valid-config? merged)
      merged
      (do
        (log/warn "usage-rerank config rejected by schema; using defaults"
                  {:keys   (vec (keys (clean-map over)))
                   :errors (r/guard Exception nil
                                    (some-> (m/explain config-schema merged)
                                            :errors
                                            (->> (mapv :path))))})
        default-config))))

(m/=> resolve-config [:=> [:cat [:maybe :map]] :map])

;; =============================================================================
;; Host config seam (impure, injectable, never throws)
;; =============================================================================

(defn- host-config-value
  "Read DOTTED-KEY from the hive-mcp config, nil when the host is absent."
  [dotted-key]
  (r/guard Exception nil
           (when-let [get-val (requiring-resolve 'hive-mcp.config.core/get-config-value)]
             (get-val dotted-key))))

(defn config
  "Resolve the usage-rerank config: defaults overlaid with the host config
   map at `services.smart-search.rerank-usage`, normalised and validated. A nil
   or non-map value is ignored. `read-fn` is the injectable seam."
  ([] (config host-config-value))
  ([read-fn]
   (let [over (r/guard Exception nil (read-fn "services.smart-search.rerank-usage"))]
     (resolve-config (when (map? over) over)))))

(m/=> config [:function [:=> [:cat] :map] [:=> [:cat ifn?] :map]])

;; =============================================================================
;; Attribute normalization
;; =============================================================================

(defn epoch-ms
  "Coerce a stored timestamp to epoch milliseconds, or nil when unreadable.

   Accepts what the store actually holds and what a JVM caller may pass:
     - the printed ZonedDateTime form the hive store returns, with its zone
       id in brackets: 2026-01-14T16:04:46.801358924-03:00[America/Sao_Paulo]
     - a plain offset or instant ISO-8601 string, and a bare LocalDate
     - a java.time.ZonedDateTime, OffsetDateTime, LocalDateTime, LocalDate
       or Instant
     - any java.util.Date (inst?), and a number (already epoch ms)

   Never throws; anything else answers nil."
  [x]
  (cond
    (nil? x) nil
    (number? x) (long x)
    (instance? java.time.Instant x) (.toEpochMilli ^java.time.Instant x)
    (instance? java.time.ZonedDateTime x) (.toEpochMilli (.toInstant ^java.time.ZonedDateTime x))
    (instance? java.time.OffsetDateTime x) (.toEpochMilli (.toInstant ^java.time.OffsetDateTime x))
    (instance? java.time.LocalDateTime x)
    (.toEpochMilli (.toInstant (.atZone ^java.time.LocalDateTime x java.time.ZoneOffset/UTC)))
    (instance? java.time.LocalDate x)
    (.toEpochMilli (.toInstant (.atStartOfDay ^java.time.LocalDate x java.time.ZoneOffset/UTC)))
    (inst? x) (.getTime ^java.util.Date x)
    (string? x) (r/guard Exception nil
                         (let [s (str/trim x)]
                           (when (seq s)
                             (or (r/guard Exception nil
                                          (.toEpochMilli (.toInstant (java.time.ZonedDateTime/parse s))))
                                 (r/guard Exception nil
                                          (.toEpochMilli (.toInstant (java.time.OffsetDateTime/parse s))))
                                 (r/guard Exception nil
                                          (.toEpochMilli (java.time.Instant/parse s)))
                                 (r/guard Exception nil
                                          (.toEpochMilli (.toInstant
                                                          (.atStartOfDay (java.time.LocalDate/parse s)
                                                                         java.time.ZoneOffset/UTC))))))))
    :else nil))

(m/=> epoch-ms [:=> [:cat :any] [:maybe :int]])

(def ^:private usage-keys
  "Stored attribute → canonical key. Both the kebab and snake spellings are
   accepted because the MCP JSON path round-trips through JSON keys."
  [[:helpful-count :helpful-count] [:helpful_count :helpful-count]
   [:unhelpful-count :unhelpful-count] [:unhelpful_count :unhelpful-count]
   [:access-count :access-count] [:access_count :access-count]
   [:type :type] [:created :created] [:created-at :created] [:created_at :created]])

(defn ->usage-attrs
  "Normalize an entry (or a search result) to the attribute map the factors
   read: {:helpful-count :unhelpful-count :access-count :type :created}.
   Missing attributes stay absent; this function never invents evidence."
  [entry]
  (when (map? entry)
    (reduce (fn [acc [k canonical]]
              (let [v (get entry k)]
                (if (and (some? v) (not (contains? acc canonical)))
                  (assoc acc canonical v)
                  acc)))
            {}
            usage-keys)))

(m/=> ->usage-attrs [:=> [:cat :any] [:maybe :map]])

(defn attrs-by-id
  "Normalize a collection of entries to {id usage-attrs}. Entries without an
   :id are skipped."
  [entries]
  (into {} (keep (fn [e]
                   (when-let [id (:id e)]
                     [id (->usage-attrs e)])))
        entries))

(m/=> attrs-by-id [:=> [:cat [:maybe [:sequential :map]]] :map])

;; =============================================================================
;; Defensive coercion
;; =============================================================================

(defn count->long
  "A count attribute as a non-negative long. Accepts a number (integral or
   float), a numeric string, or nothing; ANYTHING else answers 0 rather than
   throwing, because a throw here would abort the whole rerank and let the
   caller fall back to vanilla results. NaN and infinity answer 0."
  [x]
  (cond
    (integer? x) (max 0 (long x))
    (number? x)  (let [d (double x)]
                   (if (and (not (Double/isNaN d)) (not (Double/isInfinite d)))
                     (max 0 (long d))
                     0))
    (string? x)  (or (r/guard Exception nil
                              (when-let [p (parse-long (str/trim x))]
                                (max 0 (long p))))
                     0)
    :else 0))

(m/=> count->long [:=> [:cat :any] [:and :int [:>= 0]]])

(defn- finite-or
  "D: a finite double, else FALLBACK. Keeps NaN or Infinity out of a score."
  ^double [d fallback]
  (let [x (double d)]
    (if (and (not (Double/isNaN x)) (not (Double/isInfinite x)))
      x
      (double fallback))))

;; =============================================================================
;; Factors — each neutral at 1.0 without evidence
;; =============================================================================

(defn usefulness-factor
  "Beta(alpha + helpful, beta + unhelpful) posterior mean mapped linearly onto
   the configured usefulness range. A flat prior with no feedback lands on the
   midpoint of the range, which defaults to 1.0 (neutral). Monotone increasing
   in helpful-count, decreasing in unhelpful-count."
  [{:keys [helpful-count unhelpful-count]} cfg]
  (let [h (count->long helpful-count)
        u (count->long unhelpful-count)
        {alpha :alpha beta :beta} (or (:usefulness-prior cfg) (:usefulness-prior default-config))
        alpha (double (or alpha 1.0))
        beta  (double (or beta 1.0))
        [lo hi] (or (:usefulness-range cfg) (:usefulness-range default-config))
        lo (double lo) hi (double hi)
        denom (+ alpha beta (double h) (double u))
        mu (if (pos? denom) (/ (+ alpha (double h)) denom) 0.5)
        v (+ lo (* (- hi lo) mu))]
    (finite-or v 1.0)))

(m/=> usefulness-factor
      [:=> [:cat [:maybe :map] :map] [:and :double [:>= 0.0]]])

(defn access-factor
  "1 + access-scale * ln(1 + access-count), capped at :access-cap. Zero
   accesses is exactly 1.0; the factor grows sub-linearly in access-count."
  [{:keys [access-count]} cfg]
  (let [a (count->long access-count)
        scale (double (or (:access-scale cfg) (:access-scale default-config)))
        cap   (double (or (:access-cap cfg) (:access-cap default-config)))
        v     (min cap (+ 1.0 (* scale (Math/log (+ 1.0 (double a))))))]
    (finite-or v 1.0)))

(m/=> access-factor [:=> [:cat [:maybe :map] :map] [:and :double [:>= 0.0]]])

(defn half-life-for
  "Half-life in days for a type, or nil when that type never decays. A
   no-decay type (axioms, conventions) is nil whatever the half-life table
   says; a type absent from the table takes :default-half-life.

   Accepts both spellings in CFG: the no-decay set and the table keys are
   compared as strings, so #{:axiom} and #{\"axiom\"} are the same config."
  [type cfg]
  (let [t (some-> type name)
        no-decay (into #{} (map kw->str)
                       (or (:no-decay-types cfg) (:no-decay-types default-config)))]
    (when-not (contains? no-decay t)
      (let [table (into {} (map (fn [[k v]] [(kw->str k) v]))
                        (or (:half-lives cfg) (:half-lives default-config)))
            hl (if (contains? table t)
                 (get table t)
                 (:default-half-life cfg))]
        (when (and (number? hl) (pos? (double hl)))
          (double hl))))))

(m/=> half-life-for [:=> [:cat :any :map] [:maybe :double]])

(defn recency-factor
  "0.5^(age-days / half-life(type)), or 1.0 when the type never decays, the
   entry carries no readable :created, or no clock was supplied."
  [{:keys [type created]} cfg now-ms]
  (let [hl (half-life-for type cfg)
        created-ms (epoch-ms created)]
    (if (or (nil? hl) (nil? created-ms) (nil? now-ms))
      1.0
      (let [age-days (max 0.0 (/ (double (- (long now-ms) (long created-ms))) 86400000.0))
            v        (Math/pow 0.5 (/ age-days hl))]
        (finite-or v 1.0)))))

(m/=> recency-factor [:=> [:cat [:maybe :map] :map :any] [:and :double [:>= 0.0]]])

(defn usage-factor
  "The multiplicative usage factor: usefulness^w * access^w * recency^w with
   the weights from cfg. Every factor is 1.0 without evidence and the weights
   are non-negative, so the result is exactly 1.0 for an entry the store knows
   nothing about. A non-finite result answers 1.0 (neutral), never NaN."
  [attrs cfg now-ms]
  (let [{wu :usefulness wa :access wr :recency}
        (or (:weights cfg) (:weights default-config))
        wu (double (or wu 0.0))
        wa (double (or wa 0.0))
        wr (double (or wr 0.0))
        v  (* (Math/pow (usefulness-factor attrs cfg) wu)
              (Math/pow (access-factor attrs cfg) wa)
              (Math/pow (recency-factor attrs cfg now-ms) wr))]
    (finite-or v 1.0)))

(m/=> usage-factor [:=> [:cat [:maybe :map] :map :any] [:and :double [:>= 0.0]]])

;; =============================================================================
;; Score and rerank
;; =============================================================================

(defn relevance-of
  "The existing relevance of a candidate at 0-based RANK in the relevance-only
   ordering, as a positive number: 1/(1+rank). Rank 0 is 1.0; each following
   rank loses ground, which is what an entry's usage has to overcome to move
   up."
  [rank]
  (/ 1.0 (+ 1.0 (double (max 0 (or rank 0))))))

(m/=> relevance-of [:=> [:cat :any] [:and :double [:> 0.0]]])

(defn rerank
  "PURE: reorder RESULTS by relevance(rank) * usage-factor. Ranks are read
   from the input order, so the input must already be the relevance-ordered
   candidate list. Ties keep the input order. Returns a vector of the same
   result maps — nothing is annotated, dropped or added."
  [results attrs-by-id-map cfg now-ms]
  (let [results (vec results)]
    (if (< (count results) 2)
      results
      (let [cfg (or cfg default-config)
            scored (map-indexed
                    (fn [rank r]
                      (let [attrs (or (get attrs-by-id-map (:id r)) (->usage-attrs r) {})]
                        [rank (usage-factor attrs cfg now-ms) r]))
                    results)]
        (->> scored
             (sort-by (fn [[rank usage _]]
                        [(- (* (relevance-of rank) (double usage))) rank]))
             (mapv (fn [[_ _ r]] r)))))))

(m/=> rerank [:=> [:cat [:maybe [:sequential :map]] :any [:maybe :map] :any]
              [:vector :map]])

(defn rerank-if-enabled
  "The single gate. When `:enabled?` is not true this returns RESULTS itself —
   the same vector, same objects, same order — so the off path cannot change a
   search answer. When it is true, rerank with `:config` and `:now-ms`."
  [results attrs-by-id-map {:keys [enabled? config now-ms]}]
  (if-not enabled?
    results
    (rerank results attrs-by-id-map (or config default-config) now-ms)))

(m/=> rerank-if-enabled [:=> [:cat [:maybe [:sequential :map]] :any [:maybe :map]]
                         [:maybe [:sequential :map]]])

;; =============================================================================
;; Policy seam
;; =============================================================================

(defn flag-enabled?
  "The usage-rerank flag: `true` only when the host config (or HIVE_RERANK_USAGE)
   says so. Default OFF — an unresolvable config is OFF, not ON."
  ([] (flag-enabled? nil))
  ([override?]
   (if (some? override?)
     (boolean override?)
     (r/guard Exception false
              (let [res (requiring-resolve 'hive-knowledge.memory.config/rerank-usage-enabled?)]
                (boolean (res)))))))

(m/=> flag-enabled? [:function [:=> [:cat] :boolean] [:=> [:cat :any] :boolean]])

(defn rerank-opts
  "The policy map smart-search threads into the merge: the flag, the weights,
   and the clock. `deps` injects any of :flag-fn, :config-fn, :now-fn for
   tests. Never throws.

   Resolved ONCE per search, and only as far as the flag: when it is off (the
   default) the config and the clock are not read at all, so a disabled
   rerank costs one flag resolution and nothing else."
  ([] (rerank-opts {}))
  ([{:keys [flag-fn config-fn now-fn]}]
   (let [enabled? (r/guard Exception false
                           (boolean ((or flag-fn flag-enabled?))))]
     (if-not enabled?
       {:enabled? false}
       {:enabled? true
        :config   (r/guard Exception default-config ((or config-fn config)))
        :now-ms   (r/guard Exception nil ((or now-fn #(System/currentTimeMillis))))}))))

(m/=> rerank-opts [:function [:=> [:cat] :map] [:=> [:cat :map] :map]])
