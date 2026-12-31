;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.memory.anchors
  "IMemoryAnchors provider: memory entries anchored to code locations.

   An anchor is a KG edge `memory-id -[:applies-to]-> target`, where target is
   an absolute file path or a qualified name. Reads are ONE batched lookup of
   the incoming edges of every target (`[?to ...]` over :kg-edge/to), narrowed
   by the query :scope when one is given; writes are ONE synchronous
   transaction and add only the anchors that are not already present, so a
   backfill can be re-run.

   A target with no anchored memory is ABSENT from `:anchors`, never mapped to
   [], so a total miss is {:anchors {}} and anchor-annotate treats it as
   identity."
  (:require [hive-contracts.ports :as p]
            [hive-knowledge.host.kg :as host-kg]
            [malli.core :as m]
            [taoensso.timbre :as log]))

(def anchor-relation
  "The KG relation an anchor edge carries."
  :applies-to)

(def default-row-limit
  "Rows returned per target when the query names no :limit."
  5)

;; =============================================================================
;; Collect: the edge-store port
;; =============================================================================

(defprotocol IAnchorEdges
  "Port: the KG edge reads and writes an anchor provider needs."
  (-edges-to [this targets scope]
    "{target [edge]} of edges entering `targets`, in one round trip. A non-nil
     `scope` restricts the read to edges carrying that :kg-edge/scope.")
  (-add-edges! [this edges]
    "Persist `edges` in ONE SYNCHRONOUS transaction and answer how many are
     durably stored. Anything but a number reads as 0."))

(defrecord HostAnchorEdges []
  IAnchorEdges
  ;; The host's batch reader takes an indexed collection, not a set.
  (-edges-to [_ targets scope] (or (host-kg/batch-get-edges-to (vec targets) scope) {}))
  ;; add-edges-sync! bypasses the coalescing queue, so the edges are durable
  ;; when it returns: the count is of DURABLE rows, which is what :written
  ;; means. Host absence answers an (r/err ..) map, so only a sequential id
  ;; vector is a write.
  (-add-edges! [_ edges]
    (let [ids (host-kg/add-edges-sync! (vec edges))]
      (if (sequential? ids) (count ids) 0))))

;; =============================================================================
;; Promote: pure
;; =============================================================================

(defn- anchor-edge? [e]
  (and (= anchor-relation (:kg-edge/relation e))
       (string? (:kg-edge/from e))))

(defn anchor-rows
  "AnchorResult for `targets` from `edges-by-target` ({target [edge]}).
   Only :applies-to edges count. At most `limit` rows per target, newest
   confidence first; :truncated? is true when any target was cut. Targets
   with no anchor are absent."
  [targets edges-by-target limit]
  (let [per-target (for [t (distinct targets)
                         :let [rows (->> (get edges-by-target t)
                                         (filter anchor-edge?)
                                         (sort-by #(- (or (:kg-edge/confidence %) 1.0)))
                                         (map (fn [e] {:id (:kg-edge/from e)
                                                       :target t
                                                       :relation (:kg-edge/relation e)}))
                                         (distinct))]
                         :when (seq rows)]
                     [t rows])
        truncated? (boolean (some (fn [[_ rows]] (> (count rows) limit)) per-target))]
    (cond-> {:anchors (into {} (map (fn [[t rows]] [t (vec (take limit rows))])) per-target)}
      truncated? (assoc :truncated? true))))

(defn missing-anchors
  "The anchors in `anchors` that have no :applies-to edge in
   `edges-by-target`, deduplicated."
  [anchors edges-by-target]
  (let [present (into #{}
                      (comp (mapcat val)
                            (filter anchor-edge?)
                            (map (juxt :kg-edge/from :kg-edge/to)))
                      edges-by-target)]
    (->> anchors
         (map #(select-keys % [:id :target]))
         (distinct)
         (remove #(present [(:id %) (:target %)]))
         (vec))))

;; =============================================================================
;; Pipeline
;; =============================================================================

(defn anchors-for*
  "AnchorResult for `query` read through `edges`, honouring its :scope.
   Never throws."
  [edges {:keys [targets limit scope]}]
  (let [targets (into [] (comp (filter string?) (distinct)) targets)]
    (if (empty? targets)
      {:anchors {}}
      (try
        (anchor-rows targets (-edges-to edges targets scope) (or limit default-row-limit))
        (catch Exception e
          (log/warn "memory-anchors: read failed:" (ex-message e))
          {:anchors {}})))))

(defn- edge-spec
  "One :applies-to edge spec, as the host write takes it."
  [id target]
  {:from id :to target :relation anchor-relation :source-type :automated})

(defn- still-missing
  "The `pairs` that have no :applies-to edge, re-read from `edges`."
  [edges pairs]
  (let [by-target (-edges-to edges (into [] (comp (map second) (distinct)) pairs) nil)]
    ;; missing-anchors yields {:id :target} maps; the caller works in pairs
    (mapv (juxt :id :target)
          (missing-anchors (mapv (fn [[id target]] {:id id :target target}) pairs)
                           by-target))))

(defn- write-anchors!
  "Persist the (id, target) `pairs` through `edges` in ONE transaction and
   answer the number durably stored. On a batch failure, re-read and retry
   only the still-missing pairs one edge at a time."
  [edges pairs]
  (try
    (let [n (-add-edges! edges (mapv (fn [[id target]] (edge-spec id target)) pairs))]
      (if (and (number? n) (pos? n)) n 0))
    (catch Exception e
      (log/warn "memory-anchors: batched write failed, retrying per edge:" (ex-message e))
      (let [remaining (still-missing edges pairs)
            landed (- (count pairs) (count remaining))]
        (+ landed
           (reduce (fn [written [id target]]
                     (try
                       (let [n (-add-edges! edges [(edge-spec id target)])]
                         (if (and (number? n) (pos? n)) (inc written) written))
                       (catch Exception e2
                         (log/warn "memory-anchors: edge write failed for"
                                   (pr-str [id target]) ":" (ex-message e2))
                         written)))
                   0
                   remaining))))))

(defn anchor-write!*
  "Persist `anchors` through `edges`, skipping those already present.
   Returns {:written n :skipped n}, where :written counts DURABLY stored
   anchors. Never throws."
  [edges anchors]
  (let [anchors (filterv #(and (string? (:id %)) (string? (:target %))) anchors)]
    (try
      (let [existing (if (seq anchors)
                       (-edges-to edges (into [] (comp (map :target) (distinct)) anchors) nil)
                       {})
            todo (missing-anchors anchors existing)
            written (if (seq todo) (write-anchors! edges (mapv (juxt :id :target) todo)) 0)]
        {:written written :skipped (- (count anchors) written)})
      (catch Exception e
        (log/warn "memory-anchors: write failed:" (ex-message e))
        {:written 0 :skipped (count anchors)}))))

;; =============================================================================
;; Boundary
;; =============================================================================

(defrecord KnowledgeMemoryAnchors [edges]
  p/IMemoryAnchors
  (anchors-for [_ query] (anchors-for* edges query))
  (anchor-write! [_ anchors] (anchor-write!* edges anchors)))

(defn ->memory-anchors
  "The IMemoryAnchors provider over `edges` (default: the host KG)."
  ([] (->memory-anchors (->HostAnchorEdges)))
  ([edges] (->KnowledgeMemoryAnchors edges)))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private EdgesByTarget [:map-of :string [:sequential :map]])

(def ^:private AnchorResult
  [:map
   [:anchors [:map-of :string [:sequential [:map [:id :string] [:target :string]]]]]
   [:truncated? {:optional true} :boolean]])

(m/=> anchor-rows [:=> [:cat [:sequential :string] [:maybe EdgesByTarget] pos-int?] AnchorResult])
(m/=> missing-anchors [:=> [:cat [:sequential :map] [:maybe EdgesByTarget]]
                       [:vector [:map [:id :string] [:target :string]]]])
(m/=> anchors-for* [:=> [:cat :any :map] AnchorResult])
(m/=> anchor-write!* [:=> [:cat :any [:sequential :map]]
                      [:map [:written :int] [:skipped :int]]])
