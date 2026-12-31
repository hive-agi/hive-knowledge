;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.navigate.traverse-test
  "neighbor-view over its m/=> contract: the route projection keeps the
   neighbor id, relation and confidence, adds :depth for outline/focus and
   :from for focus only."
  (:require [clojure.test :refer [deftest is]]
            [hive-knowledge.graph.navigate.traverse :as traverse]
            [hive-knowledge.graph.schemas :as gs]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]
            [malli.core :as m]))

(def ^:private out-schema
  [:map
   [:node-id [:maybe :string]]
   [:confidence [:maybe number?]]
   [:relation [:maybe :keyword]]
   [:predicate {:optional true} :string]
   [:depth {:optional true} [:maybe :int]]
   [:from {:optional true} [:maybe :string]]])

(hst/deftrifecta-from-schema neighbor-view-law
  hive-knowledge.graph.navigate.traverse/neighbor-view
  {:in  [:cat gs/Edge :any gs/Route [:maybe :int]]
   :out out-schema
   ;; :depth appears exactly for outline/focus, :from exactly for focus, and
   ;; :relation mirrors the edge's relation.
   :rel (fn [[edge _current route depth] out]
          (and (= (contains? out :depth) (boolean (#{:outline :focus} route)))
               (= (contains? out :from) (= :focus route))
               (= (:relation out) (:kg-edge/relation edge))
               (if (#{:outline :focus} route)
                 (= (:depth out) depth)
                 true)))
   :num-tests 50})

(deftest-golden neighbor-view-golden
  "test/golden/graph/navigate/neighbor-view.edn"
  (let [edge {:kg-edge/id "e1" :kg-edge/from "a" :kg-edge/to "b"
              :kg-edge/relation :refines :kg-edge/confidence 0.9
              :kg-edge/predicate "sharpens"}]
    {:outline  (traverse/neighbor-view edge "a" :outline 2)
     :focus    (traverse/neighbor-view edge "b" :focus 1)
     :frontier (traverse/neighbor-view edge "a" :frontier nil)
     :bare     (traverse/neighbor-view {:kg-edge/from "x" :kg-edge/to "y"}
                                       "x" :outline 0)}))

(deftest neighbor-view-contract-edges
  (is (m/validate out-schema
                  (traverse/neighbor-view {} "n" :focus nil)))
  (is (= "b" (:node-id (traverse/neighbor-view {:kg-edge/from "a" :kg-edge/to "b"}
                                               "a" :outline 0))))
  (is (= "a" (:node-id (traverse/neighbor-view {:kg-edge/from "a" :kg-edge/to "b"}
                                               "b" :outline 0)))
      "neighbor resolves relative to current on either side"))
