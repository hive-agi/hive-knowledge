;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.edge-reader
  "Bounded KG edge reads: the ONE road from this addon to the host's edge set.

   The host's `get-all-edges` walks every edge entity (3.6M on the live KG)
   and its scoped arity filters that walk in Clojure, so a per-request call
   with no scope paid for the whole graph. Every read here names a SCOPE
   (routed to the indexed `get-edges-by-scope`), a LIMIT (a prefix of the
   lazy batched walk), or SEEDS (bounded hops through `batch-get-edges-from`
   / `batch-get-edges-to`). A read with none of them is refused.

   `*edge-reader*` is the port, read at call time, so a suite binds a
   recording stub and asserts what was asked for (the same seam as
   activation.spread/*edge-source*)."
  (:require [hive-knowledge.host.kg :as host-kg]
            [malli.core :as m]
            [hive-knowledge.graph.schemas :as gs]))

(def default-unscoped-limit
  "Edges an unscoped whole-graph read sees at most."
  50000)

(def default-hops
  "Hops a seed neighbourhood is expanded by."
  2)

(def default-max-edges
  "Edges a seed neighbourhood holds at most."
  20000)

(def default-scoped-limit
  "Edges one scope read sees at most, cut at the host store (first by entity
   id) so a large scope is never pulled whole."
  20000)

(defn host-scoped-read
  "Edges of `scope` from host reader `fetch`, at most `limit`, asking the host
   for the bound itself ((fetch scope {:limit n})). A host without that arity
   is read whole and cut here."
  [fetch scope limit]
  (try
    (or (fetch scope {:limit limit}) [])
    (catch clojure.lang.ArityException _
      (into [] (take limit) (or (fetch scope) [])))))
(m/=> host-scoped-read [:=> [:cat ifn? :any :int] [:sequential :map]])

(defprotocol IEdgeReader
  "Port: the bounded edge reads this addon may make of the KG."
  (-scoped [this scope] "Edges whose :kg-edge/scope is `scope` (indexed).")
  (-limited [this limit] "At most `limit` edges, any scope.")
  (-from [this node-ids] "{node-id [edge]} for edges leaving `node-ids`.")
  (-to [this node-ids] "{node-id [edge]} for edges entering `node-ids`."))

(defrecord HostEdgeReader []
  IEdgeReader
  (-scoped [_ scope] (host-scoped-read host-kg/get-edges-by-scope scope default-scoped-limit))
  (-limited [_ limit] (into [] (take limit) (or (host-kg/get-all-edges) [])))
  ;; The host's batch readers take an indexed collection, not a set.
  (-from [_ node-ids] (or (host-kg/batch-get-edges-from (vec node-ids)) {}))
  (-to [_ node-ids] (or (host-kg/batch-get-edges-to (vec node-ids)) {})))

(def ^:dynamic *edge-reader*
  "The IEdgeReader every read resolves through, read per call."
  (->HostEdgeReader))

(defn- take-limit [limit edges]
  (if limit (into [] (take limit) edges) (vec edges)))

(defn read-edges
  "Edges for `scope` (a scope id, or a collection of them) and/or at most
   `limit` of them. Throws when given neither: an unbounded read of the
   whole graph is not a request this addon makes."
  [{:keys [scope limit]}]
  (when (and limit (not (pos-int? limit)))
    (throw (ex-info "edge read :limit must be a positive integer" {:limit limit})))
  (cond
    (coll? scope)
    (take-limit limit (mapcat #(-scoped *edge-reader* %) (distinct (seq scope))))

    (some? scope)
    (take-limit limit (-scoped *edge-reader* scope))

    limit
    (vec (-limited *edge-reader* limit))

    :else
    (throw (ex-info "unbounded KG edge read refused: pass :scope or :limit"
                    {:scope scope :limit limit}))))

(defn scoped-or-capped
  "Edges in `scope`, or with no scope the first `limit`
   (default `default-unscoped-limit`)."
  ([scope] (scoped-or-capped scope default-unscoped-limit))
  ([scope limit]
   (read-edges {:scope scope :limit (when (nil? scope) limit)})))

(defn- edge-key [e]
  (or (:kg-edge/id e)
      [(:kg-edge/from e) (:kg-edge/to e) (:kg-edge/relation e)]))

(defn- scope-pred [scope]
  (cond
    (nil? scope) (constantly true)
    (coll? scope) (let [s (set scope)] #(contains? s (:kg-edge/scope %)))
    :else #(= scope (:kg-edge/scope %))))

(defn- add-edges [acc edges max-edges]
  (reduce (fn [m e]
            (if (>= (count m) max-edges) (reduced m) (assoc m (edge-key e) e)))
          acc
          edges))

(defn neighborhood-edges
  "Edges within `hops` of `seed-ids`, found by batched from/to lookups of
   each ring, deduplicated, at most `max-edges`. With `scope`, only edges
   in that scope (or scopes) are kept and followed."
  ([seed-ids] (neighborhood-edges seed-ids {}))
  ([seed-ids {:keys [hops max-edges scope]
              :or {hops default-hops max-edges default-max-edges}}]
   (let [keep? (scope-pred scope)
         seeds (into #{} (filter string?) seed-ids)]
     (loop [frontier seeds seen seeds hop 0 acc {}]
       (if (or (empty? frontier) (>= hop hops) (>= (count acc) max-edges))
         (vec (vals acc))
         (let [found (->> (concat (mapcat val (-from *edge-reader* frontier))
                                  (mapcat val (-to *edge-reader* frontier)))
                          (filter keep?))
               ring (into #{}
                          (comp (mapcat (juxt :kg-edge/from :kg-edge/to))
                                (filter string?)
                                (remove seen))
                          found)]
           (recur ring (into seen ring) (inc hop)
                  (add-edges acc found max-edges))))))))

;; =============================================================================
;; Contracts
;; =============================================================================

;; read-edges THROWS (rather than answering a Result) on a non-positive limit or
;; an unbounded request: that is a programming error at the call site, not a
;; runtime outcome, so the output schema is the success shape only.
(m/=> read-edges
      [:=> [:cat [:map
                  [:scope {:optional true} gs/Scope]
                  [:limit {:optional true} [:maybe :int]]]]
       gs/EdgeVec])

(m/=> scoped-or-capped
      [:function
       [:=> [:cat gs/Scope] gs/EdgeVec]
       [:=> [:cat gs/Scope [:maybe pos-int?]] gs/EdgeVec]])

(m/=> neighborhood-edges
      [:function
       [:=> [:cat [:maybe gs/AnyColl]] gs/EdgeVec]
       [:=> [:cat [:maybe gs/AnyColl]
             [:map
              [:hops {:optional true} :int]
              [:max-edges {:optional true} pos-int?]
              [:scope {:optional true} gs/Scope]]]
        gs/EdgeVec]])
