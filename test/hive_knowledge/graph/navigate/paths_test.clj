;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.navigate.paths-test
  "path-edge-views over its m/=> contract: the `adjacent` lookup port is
   injected, id-less and unmatched edges pass through verbatim, matched
   edges gain :node-id/:predicate from the full edge view."
  (:require [clojure.test :refer [deftest is]]
            [hive-knowledge.graph.navigate.paths :as paths]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]
            [malli.core :as m]))

(def ^:private out-schema [:vector :map])

(hst/deftrifecta-from-schema path-edge-views-law
  hive-knowledge.graph.navigate.paths/path-edge-views
  {:in  [:cat [:sequential :any] [:sequential :map] ifn?]
   :out out-schema
   ;; one view per edge, in order; an edge without :kg-edge/id is returned
   ;; untouched whatever the port answers.
   ;; the generated ifn may answer non-sequentials (keywords echo), which the
   ;; port contract forbids; the law is checked under a faithful empty port.
   ;; the view walks (mapv f path-ids edges): out has (min counts) entries
   ;; and id-less edges among the paired prefix pass through verbatim.
   :rel (fn [[path-ids edges _adjacent] _out]
          (let [out (paths/path-edge-views path-ids edges (fn [_ _] []))]
            (and (= (min (count path-ids) (count edges)) (count out))
                 (every? true?
                         (map (fn [e v]
                                (if (:kg-edge/id e)
                                  (map? v)
                                  (= e v)))
                              edges out)))))
   :num-tests 50})

(deftest-golden path-edge-views-golden
  "test/golden/graph/navigate/path-edge-views.edn"
  (let [adjacent (fn [from _dir]
                   (when (= from "a")
                     [{:kg-edge/id "e1" :kg-edge/from "a" :kg-edge/to "b"
                       :kg-edge/relation :relates :kg-edge/confidence 0.9
                       :kg-edge/predicate "motivates"}]))]
    {:matched   (paths/path-edge-views ["a" "b"]
                                       [{:kg-edge/id "e1" :kg-edge/relation :relates}]
                                       adjacent)
     :unmatched (paths/path-edge-views ["a" "b"]
                                       [{:kg-edge/id "e404" :kg-edge/relation :refines}]
                                       adjacent)
     :id-less   (paths/path-edge-views ["a" "b"]
                                       [{:kg-edge/relation :depends-on}]
                                       adjacent)
     :empty     (paths/path-edge-views [] [] adjacent)}))

(deftest path-edge-views-contract
  (is (m/validate out-schema
                  (paths/path-edge-views ["x"] [{}] (fn [_ _] []))))
  (is (= [{:kg-edge/id "e1" :kg-edge/relation :relates
           :node-id "b" :predicate "motivates"}]
         (paths/path-edge-views ["a" "b"]
                                [{:kg-edge/id "e1" :kg-edge/relation :relates}]
                                (fn [_ _]
                                  [{:kg-edge/id "e1" :kg-edge/from "a" :kg-edge/to "b"
                                    :kg-edge/predicate "motivates"}])))
      "a matched edge gains the neighbor view relative to the hop's from-id"))
