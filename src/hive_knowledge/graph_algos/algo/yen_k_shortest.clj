;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.yen-k-shortest
  "Yen's algorithm for k-shortest loopless paths.

   Strategy:
   1. Compute the shortest path P_0 with Dijkstra.
   2. For each node v on P_0 (the spur node), compute the shortest path
      from v to target excluding the prefix edges shared with previously
      found paths.
   3. Concatenate the prefix (root) and the new spur path; add to a
      candidate heap if not already a known result.
   4. Pop the lowest-cost candidate; repeat until k paths or heap empty.

   Returns Result<{:paths [{:path [[from rel to] ...] :cost double} ...]}>;
   contains up to k paths."
  (:require [hive-knowledge.graph-algos.algo.dijkstra :as dijk]
            [hive-dsl.result :as r]
            [hive-knowledge.graph-algos.schema :as gs]
            [malli.core :as m]))

(defn- path->edge-set
  [path-tuples]
  (set path-tuples))

(defn- prefix-of
  "First i edges of a path."
  [path i]
  (vec (take i path)))

(defn- last-node
  "Last node of a path; nil if empty path."
  [path start]
  (if (empty? path)
    start
    (let [[_ _ last-to] (peek path)]
      last-to)))

(defn k-shortest
  "Compute up to k loopless shortest paths from `from` to `to`.

   Returns Result<{:paths [{:path :cost} ...]}>.
   :paths sorted ascending by :cost. Empty paths vec when no route."
  [edges from to k weight-fn]
  (cond
    (or (nil? k) (not (pos? k)))
    (r/err :invalid-k {:k k})

    :else
    (let [first-r (dijk/shortest-path edges from to weight-fn)]
      (if (r/err? first-r)
        (r/ok {:paths []})
        (let [{:keys [path cost]} (:ok first-r)]
          (loop [results [{:path path :cost cost}]
                 ;; Heap of {:cost :path} candidates, sorted by cost asc
                 candidates (sorted-set-by
                             (fn [a b]
                               (compare [(:cost a) (:path a)]
                                        [(:cost b) (:path b)])))]
            (if (>= (count results) k)
              (r/ok {:paths (vec (take k results))})
              ;; Build new spurs from last result
              (let [last-result (peek results)
                    last-path   (:path last-result)
                    spur-cands
                    (for [i (range (count last-path))
                          :let [root      (prefix-of last-path i)
                                spur-node (last-node root from)
                                ;; Exclude any edge that would re-form the
                                ;; same prefix→next-edge as a previous
                                ;; result with matching root.
                                excluded-edges
                                (set
                                 (keep
                                  (fn [{:keys [path]}]
                                    (when (= root (prefix-of path i))
                                      (nth path i nil)))
                                  results))
                                spur-r (dijk/shortest-path
                                        edges
                                        spur-node
                                        to
                                        weight-fn
                                        (path->edge-set excluded-edges))]
                          :when (and (r/ok? spur-r)
                                     (seq (:path (:ok spur-r))))
                          :let [spur-path (:path (:ok spur-r))
                                spur-cost (:cost (:ok spur-r))
                                ;; Root cost: sum of root edge costs
                                root-cost (reduce + 0.0
                                                  (map (fn [[_ rel _]]
                                                         (let [w (or (weight-fn rel) 0.0)]
                                                           (if (zero? w)
                                                             Double/POSITIVE_INFINITY
                                                             (/ 1.0 w))))
                                                       root))
                                full-path (vec (concat root spur-path))]]
                      {:cost (+ root-cost spur-cost) :path full-path})
                    new-cands  (apply conj candidates spur-cands)
                    seen-paths (set (map :path results))
                    next-cand  (some (fn [c]
                                       (when-not (contains? seen-paths (:path c))
                                         c))
                                     new-cands)]
                (if (nil? next-cand)
                  (r/ok {:paths (vec (take k results))})
                  (recur (conj results next-cand)
                         (disj new-cands next-cand)))))))))))

(m/=> k-shortest [:=> [:cat gs/Arcs :any :any :any gs/WeightFn] gs/PathsResult])
