(ns hive-knowledge.dsl.response
  "Response compression implementations for token efficiency.

   Strips verbose fields, abbreviates keys, and omits defaults
   from MCP tool responses to reduce agent token consumption.

   Format modes:
   - :full    — current behavior, no transformation
   - :compact — strip verbose fields (staleness-*, content-hash, etc.)
   - :minimal — IDs + preview only, abbreviated keys

   Wired into the MCP response pipeline via wrap-handler-compress
   in server/routes.clj. Activated when `compact` param is truthy.

   Registry keys:
     :dr/omit      — omit-defaults
     :dr/strip     — strip-verbose
     :dr/abbrev    — abbreviate-keys
     :dr/entry     — minimal-entry
     :dr/compact   — compact-response
     :dr/minimal   — minimal-response
     :dr/compress  — compress (mode dispatcher)
     :dr/text      — compress-mcp-text
     :dr/content   — compress-content
     :dr/batch-op  — compress-batch-op
     :dr/batch-env — compress-batch-envelope

   Design: mirrors DSL verb param aliases for key abbreviation."
  (:require [clojure.data.json :as json]
            [hive-dsl.result :refer [rescue]]
            [malli.core :as m]))

;; =============================================================================
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;;
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;;
;; This file is part of hive-knowledge.
;;
;; See LICENSE.
;; =============================================================================

;; =============================================================================
;; Verbose Fields (stripped in :compact and :minimal modes)
;; =============================================================================

(def verbose-fields
  "Fields that are internal/rarely needed by agents.
   Includes both kebab-case (Clojure) and snake_case (JSON) variants."
  #{;; Staleness tracking (KG disc internals)
    :staleness-alpha   :staleness_alpha
    :staleness-beta    :staleness_beta
    :staleness-source  :staleness_source
    :staleness-depth   :staleness_depth
    ;; Grounding metadata
    :grounded-at       :grounded_at
    :grounded-from     :grounded_from
    ;; Content hashing
    :content-hash      :content_hash
    :source-hash       :source_hash
    ;; Source file tracking
    :source-file       :source_file
    :source_type
    ;; Access/helpfulness counters
    :access-count      :access_count
    :helpful-count     :helpful_count
    :unhelpful-count   :unhelpful_count
    ;; Abstraction metadata
    :abstraction-level :abstraction_level
    :knowledge-gaps    :knowledge_gaps
    ;; KG edge lists (verbose on get-full)
    :kg_outgoing       :kg_outgoing_ids :kg-outgoing
    :kg_incoming       :kg_incoming_ids :kg-incoming
    ;; Edge metadata (verbose)
    :last_verified     :last-verified
    :created_by        :created-by
    :created_at        :created-at
    ;; Raw document text (duplicate of content)
    :document})

;; =============================================================================
;; Key Abbreviation Map (mirrors DSL verb param aliases)
;; =============================================================================

(def abbreviation-map
  "Verbose key → short alias mapping.
   Mirrors the param aliases from dsl/verbs.clj for consistency."
  {:content     :c
   :tags        :t
   :type        :T
   :created     :cr
   :id          :id  ;; keep as-is
   :duration    :d
   :preview     :pv
   :project-id  :pid
   :project_id  :pid
   :distance    :dist
   :relation    :rel
   :confidence  :conf
   :node-id     :nid
   :node_id     :nid
   :scope       :sc
   :from        :f
   :to          :to  ;; keep as-is (already short)
   :depth       :dp
   :path        :pt
   :success     :ok
   :message     :msg
   :error       :err
   :count       :n
   :results     :rs
   :entries     :es
   :updated     :up
   :description :desc
   :query       :q})

;; =============================================================================
;; Core Compression Functions (Registry :dr/omit, :dr/strip, :dr/abbrev)
;; =============================================================================

(defn omit-defaults
  "Remove fields with nil, empty collection, zero, or empty-string values.
   Uses transient for performance on large maps.

   Registry key: :dr/omit

   Args:
     m — map to process

   Returns:
     Map with default values removed"
  [m]
  (when (map? m)
    (persistent!
     (reduce-kv
      (fn [acc k v]
        (cond
          (nil? v)                          acc
          (and (coll? v) (empty? v))        acc
          (and (number? v) (zero? v))       acc
          (and (string? v) (= "" v))        acc
          (and (boolean? v) (false? v))     acc
          :else                             (assoc! acc k v)))
      (transient {})
      m))))

(defn strip-verbose
  "Remove verbose/internal fields from a response map.
   Preserves all fields not in the verbose-fields set.

   Registry key: :dr/strip

   Args:
     m — map to process

   Returns:
     Map with verbose fields removed"
  [m]
  (when (map? m)
    (persistent!
     (reduce-kv
      (fn [acc k v]
        (if (contains? verbose-fields k)
          acc
          (assoc! acc k v)))
      (transient {})
      m))))

(defn abbreviate-keys
  "Replace verbose keys with short aliases from abbreviation-map.
   Keys not in the map are passed through unchanged.

   Registry key: :dr/abbrev

   Args:
     m — map to process

   Returns:
     Map with abbreviated keys"
  [m]
  (when (map? m)
    (persistent!
     (reduce-kv
      (fn [acc k v]
        (assoc! acc (get abbreviation-map k k) v))
      (transient {})
      m))))

(defn- content->preview
  "Extract a short preview string from content, max 80 chars.

   Args:
     content — string, map, or other value to preview

   Returns:
     Preview string (max 80 chars, ellipsized if needed)"
  [content]
  (when content
    (let [s (cond
              (string? content) content
              (map? content)    (or (:description content)
                                    (:title content)
                                    (json/write-str content))
              :else             (str content))
          max-len 80]
      (if (> (count s) max-len)
        (str (subs s 0 (- max-len 3)) "...")
        s))))

(defn minimal-entry
  "Reduce an entry-like map to IDs + preview + abbreviated keys only.
   Designed for memory entries, KG nodes, search results.

   Registry key: :dr/entry

   Args:
     m — entry map (must have :id)

   Returns:
     Minimal map with :id, :T (type), :pv (preview), :t (tags), :cr (created)"
  [m]
  (let [preview (or (:preview m) (content->preview (:content m)))]
    (cond-> {:id (:id m)}
      (:type m)    (assoc :T (:type m))
      preview      (assoc :pv preview)
      (seq (:tags m))    (assoc :t (:tags m))
      (:created m) (assoc :cr (:created m)))))

;; =============================================================================
;; Recursive Compression Pipelines (Registry :dr/compact, :dr/minimal)
;; =============================================================================

(defn compact-response
  "Apply :compact compression: strip verbose fields + omit defaults.
   Recurses into nested maps and vectors.

   Registry key: :dr/compact

   Args:
     data — data structure to compress

   Returns:
     Compressed data (same shape, reduced content)"
  [data]
  (cond
    (map? data)
    (let [compressed (-> data strip-verbose omit-defaults)]
      (persistent!
       (reduce-kv
        (fn [acc k v]
          (assoc! acc k (compact-response v)))
        (transient {})
        compressed)))

    (sequential? data)
    (mapv compact-response data)

    :else data))

(defn minimal-response
  "Apply :minimal compression: IDs + preview + abbreviated keys.
   Entry-like maps (those with :id) get reduced to minimal-entry.
   Container maps get abbreviated keys with recursive descent.

   Registry key: :dr/minimal

   Args:
     data — data structure to compress

   Returns:
     Minimally compressed data"
  [data]
  (cond
    (map? data)
    (if (:id data)
      ;; Entry-like map: reduce to minimal
      (minimal-entry data)
      ;; Container map: abbreviate keys, recurse into values
      (persistent!
       (reduce-kv
        (fn [acc k v]
          (assoc! acc
                  (get abbreviation-map k k)
                  (minimal-response v)))
        (transient {})
        data)))

    (sequential? data)
    (mapv minimal-response data)

    :else data))

;; =============================================================================
;; Mode Dispatcher (Registry :dr/compress)
;; =============================================================================

(defn compress
  "Apply compression by mode.

   Registry key: :dr/compress

   Modes:
   - :full / nil  → identity (no compression)
   - :compact     → strip verbose fields + omit defaults
   - :minimal     → IDs + preview only + abbreviated keys

   Accepts keyword or string mode names from MCP params.

   Args:
     data — data to compress
     mode — compression mode (:full, :compact, :minimal)

   Returns:
     Compressed data according to mode"
  [data mode]
  (let [mode-kw (keyword (or mode :full))]
    (case mode-kw
      :full    data
      :compact (compact-response data)
      :minimal (minimal-response data)
      ;; Unknown mode: default to compact
      (compact-response data))))

;; =============================================================================
;; MCP Text Response Compression (Registry :dr/text, :dr/content)
;; =============================================================================

(defn compress-mcp-text
  "Compress the :text field of an MCP response content item.

   Registry key: :dr/text

   Parses the JSON :text, applies compression, re-serializes.

   Pass-through when:
   - mode is :full or nil
   - :text is not parseable JSON
   - response has :isError true

   Args:
     item  — MCP content item {:type \"text\" :text \"...\"}
     mode  — compression mode keyword (:compact, :minimal, :full)

   Returns:
     Processed content item (may be modified)"
  [item mode]
  (let [mode-kw (keyword (or mode :full))]
    (if (or (= :full mode-kw)
            (:isError item)
            (not= "text" (:type item)))
      item
      (rescue item
        (let [parsed (json/read-str (:text item) :key-fn keyword)
                      compressed (compress parsed mode-kw)]
                  (assoc item :text (json/write-str compressed)))))))

(defn compress-content
  "Compress all content items in an MCP content vector.

   Registry key: :dr/content

   Args:
     content — vector of MCP content items [{:type \"text\" :text \"...\"}]
     mode    — compression mode

   Returns:
     Processed content vector"
  [content mode]
  (if (or (nil? mode) (= :full (keyword mode)))
    content
    (mapv #(compress-mcp-text % mode) content)))

;; =============================================================================
;; Batch Envelope Compression (Registry :dr/batch-op, :dr/batch-env)
;; =============================================================================
;;
;; Structural compression for the multi-tool batch response envelope.
;; Applied BEFORE JSON serialization (inside format-results), complementing
;; the generic wrap-handler-compress which operates on serialized JSON text.
;;
;; Transformations:
;; - Omit :success true (default assumption — most ops succeed)
;; - Short keys: :result → :r, :error → :e, :summary → :s, :waves → :ws
;; - Summary sub-keys: :total → :n, :success → :ok, :failed → :f, :waves → :w
;; - Single-op flatten: unwrap single result from envelope structure

(defn compress-batch-op
  "Compress a single formatted batch operation result.

   Registry key: :dr/batch-op

   - Omits :success when true (default assumption: success)
   - Short keys: :result → :r, :error → :e
   - :id stays as-is

   Input:  {:id \"op-1\" :success true :result \"{...}\"}
   Output: {:id \"op-1\" :r \"{...\"}

   Args:
     op — operation result map

   Returns:
     Compressed operation result"
  [{:keys [id success result error]}]
  (cond-> {:id id}
    (not success) (assoc :ok false)
    result        (assoc :r result)
    error         (assoc :e error)))

(defn- compress-batch-summary
  "Compress batch summary to short keys.
   {:total 3 :success 2 :failed 1 :waves 2} → {:n 3 :ok 2 :f 1 :w 2}
   Omits zero-valued fields except :n (total).

   Args:
     summary — summary map with counts

   Returns:
     Compressed summary map"
  [{:keys [total success failed waves]}]
  (cond-> {:n total}
    (and success (pos? success)) (assoc :ok success)
    (and failed (pos? failed))   (assoc :f failed)
    (and waves (pos? waves))     (assoc :w waves)))

(defn compress-batch-envelope
  "Compress a formatted batch execution response envelope.
   Applied to the structured output map BEFORE JSON serialization.

   Registry key: :dr/batch-env

   Transformations:
   - Omit :success true (default assumption)
   - Summary → :s with short keys (:n, :ok, :f, :w)
   - Waves → :ws with compressed op results
   - Errors → :es
   - Single-op flatten: unwrap single result from envelope

   Accepts the output map shape produced by format-results:
   {:success bool
    :summary {:total N :success M :failed F :waves W}
    :waves {\"wave_1\" [{:id ... :success ... :result ...}]}
    :errors [...] :dry_run true :plan {...}}

   Args:
     envelope — batch response envelope map

   Returns:
     Compressed envelope (or flattened single-op result)"
  [{:keys [success summary waves errors dry_run plan] :as _envelope}]
  (let [;; Collect all ops across all waves for flatten check
        all-ops (when waves (into [] (mapcat val) waves))
        single-op? (and (= 1 (count all-ops))
                        (not dry_run)
                        (nil? errors))]
    (if single-op?
      ;; Flatten: return just the compressed single op result
      (compress-batch-op (first all-ops))
      ;; Multi-op: compressed envelope
      (let [compressed-waves (when waves
                               (into {}
                                     (map (fn [[w ops]]
                                            [w (mapv compress-batch-op ops)]))
                                     waves))]
        (cond-> {}
          (not success)    (assoc :ok false)
          summary          (assoc :s (compress-batch-summary summary))
          compressed-waves (assoc :ws compressed-waves)
          (seq errors)     (assoc :es errors)
          dry_run          (assoc :dr true)
          plan             (assoc :plan plan))))))

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(def ModeArg
  "A compression mode as MCP params carry it: keyword, string or nil (= :full).
   An unknown mode compresses as :compact."
  [:maybe [:or [:enum :full :compact :minimal] [:enum "full" "compact" "minimal"]]])

(def McpItem
  "One MCP content item, {:type \"text\" :text \"...\"} in the common case."
  [:map [:type {:optional true} :string] [:text {:optional true} :string]
   [:isError {:optional true} :boolean]])

(def EntryIn
  "An entry-like map: memory entry, KG node, search hit."
  [:map [:id :any]
   [:type {:optional true} :any]
   [:preview {:optional true} [:maybe :string]]
   [:content {:optional true} [:maybe [:or :string [:map-of :keyword :string]]]]
   [:tags {:optional true} [:maybe [:sequential :string]]]
   [:created {:optional true} :any]])

(def MinimalEntry
  "minimal-entry output: the id plus whichever short keys had a value."
  [:map {:closed true} [:id :any] [:T {:optional true} :any]
   [:pv {:optional true} [:maybe :string]] [:t {:optional true} :any]
   [:cr {:optional true} :any]])

(def ^:private BatchOp
  [:map [:id {:optional true} :any] [:success {:optional true} :any]
   [:result {:optional true} :any] [:error {:optional true} :any]])

(def CompressedOp
  "compress-batch-op output: :ok false only on failure, :r/:e when present."
  [:map {:closed true} [:id :any] [:ok {:optional true} [:= false]]
   [:r {:optional true} :any] [:e {:optional true} :any]])

(def BatchEnvelope
  "format-results output as compress-batch-envelope reads it. Summary counts
   are numbers (compared with pos?); errors anything seq accepts."
  [:maybe
   [:map
    [:success {:optional true} :any]
    [:summary {:optional true}
     [:maybe [:map [:total {:optional true} :any]
              [:success {:optional true} [:maybe :int]]
              [:failed {:optional true} [:maybe :int]]
              [:waves {:optional true} [:maybe :int]]]]]
    [:waves {:optional true} [:maybe [:map-of :string [:sequential BatchOp]]]]
    [:dry_run {:optional true} :any]
    [:plan {:optional true} :any]
    [:errors {:optional true} [:maybe [:sequential :any]]]]])

;; The three map passes answer nil for a non-map and a map otherwise.
(m/=> omit-defaults [:=> [:cat :any] [:maybe :map]])
(m/=> strip-verbose [:=> [:cat :any] [:maybe :map]])
(m/=> abbreviate-keys [:=> [:cat :any] [:maybe :map]])
(m/=> minimal-entry [:=> [:cat EntryIn] MinimalEntry])
;; The recursive passes take any data and answer the same kind (map -> map,
;; sequential -> vector, scalar unchanged); the kind law is a facet relation,
;; since a schema cannot tie the output kind to the input's.
(m/=> compact-response [:=> [:cat :any] :any])
(m/=> minimal-response [:=> [:cat :any] :any])
(m/=> compress [:=> [:cat :any ModeArg] :any])
(m/=> compress-mcp-text [:=> [:cat McpItem ModeArg] McpItem])
(m/=> compress-content [:=> [:cat [:maybe [:sequential McpItem]] ModeArg]
                        [:maybe [:sequential McpItem]]])
(m/=> compress-batch-op [:=> [:cat BatchOp] CompressedOp])
(m/=> compress-batch-envelope [:=> [:cat BatchEnvelope] :map])
