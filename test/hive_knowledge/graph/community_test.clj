;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.community-test
  "Trifecta facet for graph.community/labels->communities (the pure Louvain
   label -> size-banded communities projection). detect-scoped, cohesion-filter
   and mean-cohesion read the host KG through edges/similarity; they are
   contracted in src and exercised through their callers."
  (:require [hive-schemas.coverage :as cov]
            [hive-schemas.test :as hst]
            [hive-knowledge.graph.community :as community]))

;; =============================================================================
;; Single-tuple projection
;; =============================================================================

(defn- labels->communities-of [[labels opts]]
  (community/labels->communities labels opts))

;; =============================================================================
;; Pure facet
;; =============================================================================

(hst/deftrifecta-from-schema labels->communities-law
  hive-knowledge.graph.community-test/labels->communities-of
  {:in        [:tuple
               [:map-of [:enum "a" "b" "c" "d" "e" "f" "g" "h"]
                [:enum 0 1 2]]
               [:maybe [:map {:closed true}
                        [:min-size {:optional true} [:enum 1 2 3]]
                        [:max-size {:optional true} [:enum 3 4 8]]]]]
   :out       [:vector :map]
   :rel       (fn [[labels opts] out]
                (let [min-size (or (:min-size opts) community/default-min-size)
                      max-size (or (:max-size opts) community/default-max-size)
                      grouped  (reduce (fn [acc [nid c]] (update acc c (fnil conj #{}) nid))
                                       {} labels)
                      expected (->> grouped
                                    (filter (fn [[_ members]]
                                              (<= min-size (count members) max-size)))
                                    (map first)
                                    set)]
                  (and (= expected (set (map :community out)))
                       ;; members match the grouping exactly
                       (every? (fn [{:keys [community members]}]
                                 (= members (get grouped community)))
                               out)
                       ;; each community id appears at most once
                       (= (count out) (count (distinct (map :community out)))))))
   :num-tests 100})

;; =============================================================================
;; Coverage gate
;; =============================================================================

(cov/deftest-contract-coverage community-is-contracted
  {:paths  ["src/hive_knowledge/graph/community.clj"]
   :exempt {}})
