;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.lsp-inference.tools.analytics
  "L1+L2 analytical calculations — transitive-callers BFS, fan-metric
   classification, namespace-level stats aggregation.

   Pure. Consumes primitives from lsp-inference.tools.kg-layer and
   returns plain Clojure data. No IO, no logging."
  (:require [hive-knowledge.lsp-inference.tools.kg-layer :as kg]
            [malli.core :as m]))

;; =============================================================================
;; L1+L2: Transitive Caller Traversal (Calculation)
;; =============================================================================

(defn transitive-callers
  "Find transitive callers up to depth N via BFS. Pure calculation."
  [call-graph target-ns target-fn max-depth]
  (loop [frontier [{:ns (str target-ns) :fn (str target-fn)}]
         visited  #{}
         depth    0
         result   []]
    (if (or (>= depth max-depth) (empty? frontier))
      result
      (let [new-callers (mapcat (fn [{:keys [ns fn]}]
                                  (kg/find-callers call-graph ns fn))
                                frontier)
            novel       (remove #(visited (str (:ns %) "/" (:fn %))) new-callers)
            novel-keys  (set (map #(str (:ns %) "/" (:fn %)) novel))]
        (recur (vec novel)
               (into visited novel-keys)
               (inc depth)
               (into result (map #(assoc % :depth (inc depth)) novel)))))))

;; =============================================================================
;; L2: Classify a Symbol in Fan Metrics (Calculation)
;; =============================================================================

(defn classify-symbol
  "Classify a single symbol key in fan-metrics classified data.
   Returns 'hotspot', 'hub', 'complex', or 'normal'. Pure."
  [classified fk]
  (cond
    (some #(= fk (:key %)) (:hotspots classified)) "hotspot"
    (some #(= fk (:key %)) (:hubs classified))     "hub"
    (some #(= fk (:key %)) (:complex classified))  "complex"
    :else                                           "normal"))

;; =============================================================================
;; L2: Namespace-Level Stats Aggregation (Calculation)
;; =============================================================================

(defn aggregate-ns-stats
  "Aggregate per-namespace statistics from var-defs + fan-metrics + purity.
   Pure calculation."
  [var-defs fan-metrics purity-map]
  (->> var-defs
       (group-by #(str (:ns %)))
       (mapv (fn [[ns-name vds]]
               (let [ns-fan (->> vds
                                 (keep (fn [vd] (get fan-metrics (kg/fan-key vd))))
                                 (reduce (fn [acc {:keys [fan-in fan-out]}]
                                           {:fan-in  (+ (:fan-in acc) (or fan-in 0))
                                            :fan-out (+ (:fan-out acc) (or fan-out 0))})
                                         {:fan-in 0 :fan-out 0}))
                     pure-count (->> vds
                                     (filter (fn [vd]
                                               (= :pure
                                                  (:purity (get purity-map (kg/fan-key vd))))))
                                     count)
                     total (count vds)]
                 {:ns           ns-name
                  :var-count    total
                  :fan-in       (:fan-in ns-fan)
                  :fan-out      (:fan-out ns-fan)
                  :purity-ratio (if (pos? total)
                                  (double (/ pure-count total))
                                  0.0)})))))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> transitive-callers
      [:=> [:cat [:sequential :any] :any :any nat-int?]
       [:vector :map]])

(m/=> classify-symbol
      [:=> [:cat [:map
                  [:hotspots {:optional true} [:sequential :map]]
                  [:hubs     {:optional true} [:sequential :map]]
                  [:complex  {:optional true} [:sequential :map]]]
            :string]
       [:enum "hotspot" "hub" "complex" "normal"]])

(m/=> aggregate-ns-stats
      [:=> [:cat [:sequential :map] :map :map]
       [:vector [:map
                 [:ns           :string]
                 [:var-count    nat-int?]
                 [:fan-in       nat-int?]
                 [:fan-out      nat-int?]
                 [:purity-ratio :double]]]])
