;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.similarity-facets-test
  "Trifecta facets for the pure similarity metrics in graph.similarity:
   neighbor-overlap, edge-type-similarity, structural-similarity and the
   record-edge-write dirty-state fold.

   relation-signature and the batch/find/read fns hit the host KG; they are
   contracted in src and exercised by the datascript-backed similarity-test,
   not here."
  (:require [clojure.set :as set]
            [hive-schemas.coverage :as cov]
            [hive-schemas.test :as hst]
            [hive-knowledge.graph.similarity :as sim]))

;; =============================================================================
;; Generator vocabulary
;; =============================================================================

(def ^:private GenSig
  "A relation signature, small enough for overlap to happen by generation."
  [:map
   [:outgoing-types [:map-of [:enum :implements :refines :depends-on] [:int {:min 1 :max 4}]]]
   [:incoming-types [:map-of [:enum :implements :refines :depends-on] [:int {:min 1 :max 4}]]]
   [:outgoing-neighbors [:set [:enum "a" "b" "c" "d"]]]
   [:incoming-neighbors [:set [:enum "a" "b" "c" "d"]]]
   [:degree [:int {:min 0 :max 8}]]])

;; =============================================================================
;; Single-tuple projections
;; =============================================================================

(defn- neighbor-overlap-of [[a b]] (sim/neighbor-overlap a b))
(defn- edge-type-of [[a b]] (sim/edge-type-similarity a b))
(defn- structural-of [[a b]] (sim/structural-similarity a b nil))
(defn- record-edge-write-of [[state event payload]]
  (sim/record-edge-write state event payload))

;; =============================================================================
;; Pure facets
;; =============================================================================

(hst/deftrifecta-from-schema neighbor-overlap-law
  hive-knowledge.graph.similarity-facets-test/neighbor-overlap-of
  {:in        [:tuple GenSig GenSig]
   :out       [:map [:outgoing :double] [:incoming :double] [:combined :double]]
   :rel       (fn [[a b] out]
                (let [ji (fn [s t]
                           (if (and (empty? s) (empty? t))
                             1.0
                             (let [i (count (set/intersection s t))
                                   u (count (set/union s t))]
                               (if (zero? u) 0.0 (double (/ i u))))))
                      eo (ji (:outgoing-neighbors a) (:outgoing-neighbors b))
                      ei (ji (:incoming-neighbors a) (:incoming-neighbors b))]
                  (and (= eo (:outgoing out))
                       (= ei (:incoming out))
                       (= (/ (+ eo ei) 2.0) (:combined out))
                       (<= 0.0 (:combined out) 1.0))))
   :num-tests 100})

(hst/deftrifecta-from-schema edge-type-similarity-law
  hive-knowledge.graph.similarity-facets-test/edge-type-of
  {:in        [:tuple GenSig GenSig]
   :out       [:map [:outgoing :double] [:incoming :double] [:combined :double]]
   :rel       (fn [[a b] out]
                (let [mj (fn [fa fb]
                           (if (and (empty? fa) (empty? fb))
                             1.0
                             (let [ks (set/union (set (keys fa)) (set (keys fb)))
                                   smin (reduce + 0 (map #(min (get fa % 0) (get fb % 0)) ks))
                                   smax (reduce + 0 (map #(max (get fa % 0) (get fb % 0)) ks))]
                               (if (zero? smax) 0.0 (double (/ smin smax))))))
                      eo (mj (:outgoing-types a) (:outgoing-types b))
                      ei (mj (:incoming-types a) (:incoming-types b))]
                  (and (= eo (:outgoing out))
                       (= ei (:incoming out))
                       (<= 0.0 (:combined out) 1.0))))
   :num-tests 100})

(hst/deftrifecta-from-schema structural-similarity-law
  hive-knowledge.graph.similarity-facets-test/structural-of
  {:in        [:tuple GenSig GenSig]
   :out       [:map [:score :double] [:details :map]]
   :rel       (fn [[a b] out]
                (let [et (:combined (sim/edge-type-similarity a b))
                      nb (:combined (sim/neighbor-overlap a b))
                      da (:degree a 0) db (:degree b 0)
                      dg (- 1.0 (/ (double (Math/abs (- da db))) (max da db 1)))
                      expected (+ (* 0.5 et) (* 0.3 nb) (* 0.2 dg))]
                  (and (= expected (:score out))
                       (<= 0.0 (:score out) 1.0)
                       (= {:edge-type et :neighbor nb :degree dg}
                          (:details out)))))
   :num-tests 100})

(hst/deftrifecta-from-schema record-edge-write-law
  hive-knowledge.graph.similarity-facets-test/record-edge-write-of
  {:in        [:tuple
               [:map [:nodes [:set :string]] [:net :int]]
               [:enum :kg/edge-added :kg/edge-created :kg/edge-removed :unrelated/event]
               [:map [:from {:optional true} :string] [:to {:optional true} :string]]]
   :out       :map
   :rel       (fn [[state event payload] out]
                (if-let [delta (sim/edge-write-events event)]
                  (and (= (into (:nodes state)
                                (filter string? [(:from payload) (:to payload)]))
                          (:nodes out))
                       (= (+ (:net state) delta) (:net out)))
                  (= state out)))
   :num-tests 100})

;; =============================================================================
;; Coverage gate
;; =============================================================================

(cov/deftest-contract-coverage similarity-pure-is-contracted
  {:paths  ["src/hive_knowledge/graph/similarity.clj"]
   :exempt {'hive-knowledge.graph.similarity/build-signature-index
            "opts passthrough over host KG bulk reads; :node-ids/:scope options map is open"
            'hive-knowledge.graph.similarity/signature-index-cached
            "cache facade over build-signature-index; same open opts map"
            'hive-knowledge.graph.similarity/invalidate-signature-index-cache!
            "0-arg effect on the bounded atom cache"
            'hive-knowledge.graph.similarity/find-structurally-similar
            "host KG reads; exercised by datascript-backed similarity-test"
            'hive-knowledge.graph.similarity/pairwise-similarity
            "host KG reads via relation-signature"
            'hive-knowledge.graph.similarity/find-structural-roles
            "host KG reads via signature-index-cached"
            'hive-knowledge.graph.similarity/similarity-report
            "host KG reads; MCP report shape"
            'hive-knowledge.graph.similarity/classify-abstraction-level
            "heuristic merge over content; _entry-type/_tags intentionally ignored"
            'hive-knowledge.graph.similarity/classify-with-graph-position
            "host KG reads via graph-position-level"
            'hive-knowledge.graph.similarity/applied-knowledge-score
            "host KG reads via relation-signature"
            'hive-knowledge.graph.similarity/extract-knowledge-gaps
            "host KG reads via detect-dangling-references"
            'hive-knowledge.graph.similarity/detect-all-knowledge-gaps
            "host KG reads via er/scoped-or-capped"}})
