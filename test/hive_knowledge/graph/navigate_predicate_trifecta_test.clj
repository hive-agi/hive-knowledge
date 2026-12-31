;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.navigate-predicate-trifecta-test
  "Contract for predicate projection across the four graph navigation routes.
   The path lookup is injected; no live KG or core handler is required."
  (:require [clojure.test :refer [is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-knowledge.graph.navigate.paths :as paths]
            [hive-knowledge.graph.navigate.traverse :as traverse]))

(def ^:private open-edge
  {:kg-edge/id "edge-1" :kg-edge/from "a" :kg-edge/to "b"
   :kg-edge/relation :relates :kg-edge/confidence 0.9
   :kg-edge/scope "project" :kg-edge/predicate "causes"})

(def ^:private structural-edge
  {:kg-edge/id "edge-2" :kg-edge/from "a" :kg-edge/to "b"
   :kg-edge/relation :refines :kg-edge/confidence 0.8})

(def ^:private cases
  {:outline {:route :outline :edge open-edge :current "a" :depth 2}
   :focus {:route :focus :edge open-edge :current "b" :depth 1}
   :frontier {:route :frontier :edge open-edge :current "a"}
   :structural {:route :outline :edge structural-edge :current "a" :depth 1}
   :relate {:route :relate :edge open-edge :current "a"
            :core {:kg-edge/id "edge-1" :kg-edge/relation :relates
                   :kg-edge/confidence 0.9}}
   :parallel {:route :relate :edge structural-edge :current "a"
              :core {:kg-edge/id "edge-1" :kg-edge/relation :relates
                     :kg-edge/confidence 0.9}}
   :missing {:route :relate :edge open-edge :current "a"
             :core {:kg-edge/id "gone" :kg-edge/relation :refines
                    :kg-edge/confidence 0.5}}})

(defn predicate-view
  "Project one route case with a stubbed path adjacency port."
  [{:keys [route edge current depth core]}]
  (if (= route :relate)
    (first (paths/path-edge-views [current] [core]
                                   (fn [_ direction]
                                     (when (= direction :both) [edge]))))
    (traverse/neighbor-view edge current route depth)))

(def ^:private expected
  {:outline {:node-id "b" :confidence 0.9 :predicate "causes"
             :relation :relates :depth 2}
   :focus {:node-id "a" :confidence 0.9 :predicate "causes"
           :relation :relates :depth 1 :from "a"}
   :frontier {:node-id "b" :confidence 0.9 :predicate "causes"
              :relation :relates}
   :structural {:node-id "b" :confidence 0.8 :relation :refines :depth 1}
   :relate {:kg-edge/id "edge-1" :kg-edge/relation :relates
            :kg-edge/confidence 0.9 :node-id "b" :predicate "causes"}
   :parallel {:kg-edge/id "edge-1" :kg-edge/relation :relates
              :kg-edge/confidence 0.9}
   :missing {:kg-edge/id "gone" :kg-edge/relation :refines
             :kg-edge/confidence 0.5}})

(defn- projected-shape?
  [view]
  (and (map? view)
       (or (string? (:node-id view))
           (string? (:kg-edge/id view)))
       (or (not (contains? view :predicate))
           (string? (:predicate view)))))

(defn- assert-cases []
  (doseq [[name input] cases]
    (is (= (get expected name) (predicate-view input)) (str name))))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta predicate-readpath-contract
  hive-knowledge.graph.navigate-predicate-trifecta-test/predicate-view
  {:cases cases
   :golden-path "test/golden/graph/navigate-predicate.edn"
   :gen (gen/elements (vals cases))
   :pred projected-shape?
   :property-type :pred
   :num-tests 30
   :mutations [["no-view" (fn [_] nil)]
               ["wrong-neighbor" (fn [_] {:node-id "mutant"})]]
   :assert assert-cases})