;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.community
  "Topical candidate-region seeding via Louvain community detection.

   This replaces structural-role equivalence as the SEED for emergence.
   Role-equivalence groups nodes that sit the same way in the graph (a
   grab-bag of unrelated entries that merely share a graph position);
   Louvain groups nodes that are densely interconnected (a topical
   attractor). Structural similarity is retained only as a secondary
   cohesion FILTER over each seeded community, never as the seed itself.

   Scope is mandatory: Louvain over the full KG is intractable and a
   community is only meaningful within a project boundary.

   SOLID-S: seeding + cohesion filtering only."
  (:require [hive-knowledge.host.kg :as edges]
            [hive-knowledge.graph-algos.backends :as backends]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph.similarity :as sim]
            [hive-dsl.result :as r]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [malli.core :as m]))

(def ^:const default-min-size 3)
(def ^:const default-max-size 15)
(def ^:const default-cohesion 0.4)

(defn- ->louvain-edge
  "Normalize a :kg-edge/* entity to the {:from :to :relation :confidence}
   shape louvain/detect-communities consumes. (The graph-algos default
   reader returns raw :kg-edge/* maps, which louvain silently ignores.)"
  [e]
  {:from       (:kg-edge/from e)
   :to         (:kg-edge/to e)
   :relation   (:kg-edge/relation e)
   :confidence (or (:kg-edge/confidence e) 1.0)})

(defn detect-scoped
  "Run Louvain over the edges of a single scope.

   Returns Result<{:labels {node-id community-id}
                   :communities int :modularity double :iters int}>.
   Refuses to run unscoped (the seed is meaningless KG-wide and the scan
   would hang)."
  [scope & [opts]]
  (if (str/blank? (str scope))
    (r/err :scope-required {:fn `detect-scoped})
    (let [weights (adapters/make-default-weights)
          raw     (edges/get-edges-by-scope scope)
          ledges  (map ->louvain-edge raw)]
      (log/debug "community/detect-scoped" {:scope scope :raw-edges (count raw)})
      (backends/detect-louvain ledges
                               (partial p/-weight weights)
                               (select-keys (or opts {}) [:resolution :max-iter])))))

(m/=> detect-scoped [:=> [:cat :any [:maybe :map]] [:or [:map [:ok :map]] [:map [:error :keyword]]]])

(defn labels->communities
  "Invert {node-id community-id} into [{:community id :members #{...}} ...],
   keeping only communities whose size is within [min-size max-size].
   Mega-communities are dropped here — attractors are small."
  [labels & [{:keys [min-size max-size]
              :or {min-size default-min-size max-size default-max-size}}]]
  (->> labels
       (reduce (fn [acc [nid c]] (update acc c (fnil conj #{}) nid)) {})
       (keep (fn [[c members]]
               (when (<= min-size (count members) max-size)
                 {:community c :members members})))
       vec))

(m/=> labels->communities [:=> [:cat [:map-of :any :any] [:maybe :map]] [:vector :map]])

(defn- avg-similarity
  "Mean structural similarity of `member` to every other member."
  [sig-index member others]
  (let [sig-m (or (get sig-index member) (sim/relation-signature member))
        scores (keep (fn [o]
                       (when-let [sig-o (or (get sig-index o)
                                            (sim/relation-signature o))]
                         (:score (sim/structural-similarity sig-m sig-o))))
                     others)]
    (if (seq scores)
      (/ (reduce + 0.0 scores) (count scores))
      0.0)))

(defn cohesion-filter
  "Secondary structural-cohesion gate over a seeded community.

   Keeps only members whose mean structural similarity to the rest clears
   `threshold`. Returns the surviving member set, or #{} when fewer than
   `min-size` survive (a community with no cohesive core is not an
   attractor)."
  [sig-index members & [{:keys [threshold min-size]
                         :or {threshold default-cohesion min-size default-min-size}}]]
  (let [mv (vec members)
        kept (->> mv
                  (filter (fn [m]
                            (>= (avg-similarity sig-index m (remove #{m} mv))
                                threshold)))
                  set)]
    (if (>= (count kept) min-size) kept #{})))

(m/=> cohesion-filter [:=> [:cat :map [:sequential :any] [:maybe :map]] [:set :any]])

(defn mean-cohesion
  "Mean pairwise structural similarity across a member set (0.0 for < 2)."
  [sig-index members]
  (let [mv (vec members)
        n  (count mv)]
    (if (< n 2)
      0.0
      (let [scores (for [i (range n)
                         j (range (inc i) n)
                         :let [a (nth mv i) b (nth mv j)
                               sa (or (get sig-index a) (sim/relation-signature a))
                               sb (or (get sig-index b) (sim/relation-signature b))]]
                     (:score (sim/structural-similarity sa sb)))]
        (/ (reduce + 0.0 scores) (count scores))))))

(m/=> mean-cohesion [:=> [:cat :map [:sequential :any]] :double])
