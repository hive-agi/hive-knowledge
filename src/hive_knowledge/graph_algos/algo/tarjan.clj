;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.tarjan
  "Tarjan's strongly-connected-components algorithm — pure calculation.

   Iterative DFS variant; safe for deep graphs without stack overflow.

   Inputs:
     edges - seq of {:from id :to id ...} (directed)

   Output:
     Result<{:components [#{ids} ...]}> — partition of all reachable
     nodes into strongly-connected components."
  (:require [hive-dsl.result :as r]
            [hive-knowledge.graph-algos.schema :as gs]
            [malli.core :as m]))

(defn build-out-adjacency
  "Directed out-adjacency: {from-id [to-id ...]}."
  [edges]
  (reduce (fn [acc {:keys [from to]}]
            (-> acc
                (update from (fnil conj []) to)
                (update to   (fnil identity []))))
          {}
          edges))

(m/=> build-out-adjacency [:=> [:cat gs/Arcs] [:map-of :any [:vector :any]]])

(defn strongly-connected-components
  "Return Result<{:components [#{ids} ...]}> via Tarjan's SCC.

   Component sets are sorted-set-by lex string for determinism. The
   output components vector is sorted by smallest member id."
  [edges]
  (let [adj    (build-out-adjacency edges)
        nodes  (vec (sort (keys adj)))
        ;; Mutable book-keeping via volatiles for clarity (ns-private).
        index  (volatile! 0)
        idx-of (volatile! {})
        low-of (volatile! {})
        on-stk (volatile! #{})
        stack  (volatile! [])
        sccs   (volatile! [])
        strongconnect
        (fn strongconnect [v]
          (let [i @index]
            (vreset! index (inc i))
            (vswap! idx-of assoc v i)
            (vswap! low-of assoc v i)
            (vswap! stack conj v)
            (vswap! on-stk conj v))
          (doseq [w (get adj v [])]
            (cond
              (not (contains? @idx-of w))
              (do (strongconnect w)
                  (vswap! low-of assoc v
                          (min (get @low-of v) (get @low-of w))))

              (contains? @on-stk w)
              (vswap! low-of assoc v
                      (min (get @low-of v) (get @idx-of w)))))
          (when (= (get @low-of v) (get @idx-of v))
            (loop [comp #{}]
              (let [w  (peek @stack)]
                (vswap! stack pop)
                (vswap! on-stk disj w)
                (let [comp* (conj comp w)]
                  (if (= w v)
                    (vswap! sccs conj comp*)
                    (recur comp*)))))))]
    (doseq [v nodes]
      (when-not (contains? @idx-of v)
        (strongconnect v)))
    (r/ok {:components (vec (sort-by (comp str first sort) @sccs))})))

(m/=> strongly-connected-components [:=> [:cat gs/Arcs] (gs/ok-of [:map [:components [:vector [:set :any]]]])])

(defn cycles-among
  "SCCs of size ≥ 2 (true cycles, excluding self-loops)."
  [edges]
  (let [r (strongly-connected-components edges)]
    (if (r/err? r)
      r
      (r/ok {:cycles (vec (filter #(>= (count %) 2)
                                  (:components (:ok r))))}))))

(m/=> cycles-among [:=> [:cat gs/Arcs] (gs/ok-of [:map [:cycles [:vector [:set :any]]]])])
