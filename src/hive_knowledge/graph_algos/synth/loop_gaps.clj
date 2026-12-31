;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.synth.loop-gaps
  "ISynthLoop: pointer-gap detector.

   For each community (from M5), check whether any member carries one of
   the pointer tags (`library-pointer`, `meta-navigation`, `topic-pointer`).
   A gap = community size ≥ `min-size` ∧ no pointer member.

   For each gap, suggest an anchor (highest in-community-degree node) and
   emit a Finding via hivemind shout."
  (:require [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.synth.loop-communities :as comm]
            [hive-knowledge.graph-algos.synth.anchor-suggest :as anchor]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-dsl.result :as r]
            [taoensso.timbre :as log]
            [malli.core :as m]
            [hive-knowledge.graph-algos.synth.schema :as s]))

(def ^:const loop-name :gaps)
(def ^:const default-min-size 5)
(def ^:const pointer-tags #{"library-pointer" "meta-navigation" "topic-pointer"})

(def ^:private gaps-store
  "Latest emitted gaps: [{:community :members :anchor} ...]"
  (atom []))

(defn current-gaps
  []
  @gaps-store)

(defn- has-pointer-tag?
  [reader snapshot member-ids]
  (some
   (fn [tag]
     (let [hits (set (p/-node-ids-by-tag reader snapshot tag))]
       (some hits member-ids)))
   pointer-tags))

(defn- build-adjacency
  [edges]
  (reduce
   (fn [acc {:keys [from to confidence] :or {confidence 1.0}}]
     (-> acc
         (update-in [from to] (fnil + 0.0) confidence)
         (update-in [to from] (fnil + 0.0) confidence)))
   {}
   edges))

(defn- shout
  [shouter finding]
  (when shouter
    (try (shouter finding)
         (catch Exception e
           (log/warn "gaps shout failed:" (.getMessage e))))))

(defrecord GapsLoop [reader shouter]
  p/ISynthLoop
  (-loop-name [_] loop-name)
  (-run [_ snapshot opts]
    (let [min-size (or (:min-size opts) default-min-size)
          labels   @comm/community-store]
      (if (empty? labels)
        (r/err :no-communities-detected
               {:hint "Run `kg synth-run :name communities` first"})
        (let [edges  (p/-edges reader snapshot)
              adj    (build-adjacency edges)
              by-c   (group-by val labels)
              gaps   (into []
                           (keep
                            (fn [[community pairs]]
                              (let [members (mapv first pairs)]
                                (when (and (>= (count members) min-size)
                                           (not (has-pointer-tag? reader snapshot members)))
                                  {:community community
                                   :size      (count members)
                                   :members   members
                                   :anchor    (anchor/pick-anchor members adj)}))))
                           by-c)]
          (reset! gaps-store gaps)
          (doseq [g gaps]
            (shout shouter
                   {:event :pointer-gap-detected
                    :priority :normal
                    :community (:community g)
                    :size (:size g)
                    :anchor (:anchor g)}))
          (r/ok {:loop loop-name
                 :gaps-count (count gaps)
                 :gaps gaps}))))))

(defn make-loop
  ([] (make-loop nil))
  ([shouter]
   (->GapsLoop (adapters/make-default-reader) shouter)))

(def Gap
  "A community of at least min-size members with no pointer-tagged member."
  [:map [:community :any] [:size pos-int?] [:members [:vector :any]] [:anchor :any]])

(m/=> current-gaps [:=> [:cat] [:vector Gap]])
(m/=> make-loop [:function [:=> [:cat] s/SynthLoop] [:=> [:cat [:maybe ifn?]] s/SynthLoop]])
