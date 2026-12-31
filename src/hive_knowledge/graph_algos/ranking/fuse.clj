;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.ranking.fuse
  "Score fusion — combines PPR/RWR base scores with helpfulness, recency
   decay, and query tag overlap.

      fused = ppr * log1p(helpful) * recency-decay * (1 + tag-overlap)

   Pure calculation. Recency decay assumes pre-normalized scores in [0, 1]
   (1.0 = fresh, 0.0 = ancient); ranking-context supplies them."
  (:require [hive-dsl.result :as r]
            [clojure.set :as set]
            [hive-knowledge.graph-algos.schema :as gs]
            [malli.core :as m]))

(defn- log1p
  ^double [^double x]
  (Math/log (+ 1.0 x)))

(defn- tag-overlap
  ^double [node-tags query-tags]
  (if (or (empty? node-tags) (empty? query-tags))
    0.0
    (let [shared (count (set/intersection (set node-tags) (set query-tags)))
          total  (count query-tags)]
      (/ (double shared) (double total)))))

(defn- normalized-feature
  "An absent feature is neutral; present features must be normalized to [0, 1]."
  ^double [scores id]
  (let [value (get scores id 0.0)]
    (when-not (and (number? value)
                   (<= 0.0 (double value) 1.0))
      (throw (ex-info "Graph ranking feature must be normalized to [0, 1]"
                      {:id id :value value})))
    (double value)))

(defn- fused-score
  ^double
  [{:keys [helpful-by-id recency-by-id tags-by-id query-tags]
    :synth/keys [betweenness hits-auth]} id base-score]
  (let [helpful  (double (or (get helpful-by-id id) 0.0))
        recency  (double (or (get recency-by-id id) 1.0))
        node-tag (get tags-by-id id #{})
        overlap  (tag-overlap node-tag query-tags)]
    (* (double base-score)
       (log1p helpful)
       recency
       (+ 1.0 overlap)
       (+ 1.0 (normalized-feature betweenness id))
       (+ 1.0 (normalized-feature hits-auth id)))))

(defn rank
  "Fuse base scores with context signals.

   scored-nodes - {id base-score}
   context      - {:tags-by-id {id #{tags}}
                   :helpful-by-id {id helpful-count}
                   :recency-by-id {id decay-factor in [0,1]}
                   :query-tags #{tags}}

   Optional :synth/betweenness and :synth/hits-auth maps contain normalized
   [0,1] scores by id; absent features contribute a neutral factor of 1.

   Returns Result<[{:id :score :base :explain}]> sorted desc."
  [scored-nodes context]
  (if (or (nil? scored-nodes) (empty? scored-nodes))
    (r/err :empty-scores)
    (r/ok (->> scored-nodes
               (map (fn [[id base]]
                      {:id      id
                       :base    base
                       :score   (fused-score context id base)
                       :explain (cond-> {:helpful (get-in context [:helpful-by-id id] 0)
                                         :recency (get-in context [:recency-by-id id] 1.0)
                                         :overlap (tag-overlap (get-in context [:tags-by-id id] #{})
                                                               (:query-tags context #{}))}
                                  (contains? context :synth/betweenness)
                                  (assoc :betweenness (normalized-feature (:synth/betweenness context) id))
                                  (contains? context :synth/hits-auth)
                                  (assoc :hits-auth (normalized-feature (:synth/hits-auth context) id)))}))
               (sort-by :score >)
               vec))))

(m/=> rank [:=> [:cat [:maybe [:map-of :any number?]] :map] gs/RankResult])
