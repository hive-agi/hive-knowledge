;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.dijkstra
  "Edge-weighted shortest path with relation labels — pure calculation.

   Cost model:
     edge-cost(e) = 1 / (weight-fn(rel) * confidence)
   where weight-fn returns weight in [0.0, 1.0]; weight 0.0 means the edge
   is a cut and is never traversed. Higher weight ⇒ lower cost ⇒ preferred.

   Output path shape: [[from-id rel to-id] ...]; empty vec when from == to.
   Returns Result<{:path vec :cost double}> or {:error :no-path}."
  (:require [hive-dsl.result :as r]
            [hive-knowledge.graph-algos.schema :as gs]
            [malli.core :as m])
  (:import (java.util PriorityQueue)))

(defn- norm-relation
  [rel]
  (cond (keyword? rel) rel
        (string? rel)  (keyword rel)
        :else          (keyword (str rel))))

(defn build-adjacency
  "Build directed adjacency with cost per edge.

   Edges contribute symmetrically (both directions).
   weight-fn :: relation-kw -> non-negative weight; 0.0 = cut.
   exclude-edges :: set of [from-id rel to-id] to skip (used by Yen).

   Returns {from-id [{:to id :rel kw :cost double :w weight} ...]}."
  ([edges weight-fn]
   (build-adjacency edges weight-fn #{}))
  ([edges weight-fn exclude-edges]
   (let [contribs
         (mapcat
          (fn [{:keys [from to relation confidence]
                :or {confidence 1.0}}]
            (let [rel (norm-relation relation)
                  w   (* (or (weight-fn rel) 0.0) confidence)]
              (when (and (pos? w)
                         (not (contains? exclude-edges [from rel to]))
                         (not (contains? exclude-edges [to   rel from])))
                [[from {:to to   :rel rel :cost (/ 1.0 w) :w w}]
                 [to   {:to from :rel rel :cost (/ 1.0 w) :w w}]])))
          edges)]
     (reduce (fn [acc [src e]]
               (update acc src (fnil conj []) e))
             {}
             contribs))))

(m/=> build-adjacency [:function
                       [:=> [:cat gs/Arcs gs/WeightFn] [:map-of :any [:vector [:map [:to :any] [:rel :keyword] [:cost :double] [:w number?]]]]]
                       [:=> [:cat gs/Arcs gs/WeightFn [:set :any]] [:map-of :any [:vector [:map [:to :any] [:rel :keyword] [:cost :double] [:w number?]]]]]])

(defn- reconstruct
  "Walk prev pointers from end to start; returns vec of [from rel to] tuples."
  [prev start end]
  (loop [acc []
         cur end]
    (if (= cur start)
      (vec (reverse acc))
      (if-let [{:keys [from rel]} (get prev cur)]
        (recur (conj acc [from rel cur]) from)
        nil))))

(defn shortest-path
  "Dijkstra over edge-weighted graph.

   Returns Result<{:path [[from rel to] ...] :cost double}>
   or {:error :no-path :data {:from from :to to}}.

   Self-loop (from==to) returns ok with empty path + 0 cost."
  ([edges from to weight-fn]
   (shortest-path edges from to weight-fn #{}))
  ([edges from to weight-fn exclude-edges]
   (cond
     (= from to)
     (r/ok {:path [] :cost 0.0})

     :else
     (let [adj   (build-adjacency edges weight-fn exclude-edges)
           pq    (PriorityQueue. 16 (fn [a b] (compare (:cost a) (:cost b))))
           _     (.offer pq {:cost 0.0 :node from})]
       (loop [dist  {from 0.0}
              prev  {}
              seen? #{}]
         (if (.isEmpty pq)
           (r/err :no-path {:from from :to to})
           (let [{:keys [cost node]} (.poll pq)]
             (cond
               (= node to)
               (r/ok {:path (reconstruct prev from to) :cost cost})

               (contains? seen? node)
               (recur dist prev seen?)

               :else
               (let [seen?* (conj seen? node)
                     [dist* prev*]
                     (reduce
                      (fn [[d p] edge]
                        (let [nbr  (:to edge)
                              ec'  (:cost edge)
                              alt  (+ cost ec')
                              cur  (get d nbr Double/POSITIVE_INFINITY)]
                          (if (< alt cur)
                            (do
                              (.offer pq {:cost alt :node nbr})
                              [(assoc d nbr alt)
                               (assoc p nbr {:from node :rel (:rel edge)})])
                            [d p])))
                      [dist prev]
                      (get adj node []))]
                 (recur dist* prev* seen?*))))))))))

(m/=> shortest-path [:function
                     [:=> [:cat gs/Arcs :any :any gs/WeightFn] gs/PathResult]
                     [:=> [:cat gs/Arcs :any :any gs/WeightFn [:set :any]] gs/PathResult]])
