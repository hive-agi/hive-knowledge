;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.emergence-guard-test
  "Trifecta facets for the pure halves of graph.emergence-guard:
   common-ancestor, derive-scope, covered-by-existing?.

   Each :rel is written from the docstring. The coverage gate over the
   namespace lives here too. resolve-members and validate-cluster call
   lookup/get-entry (host IO); they are contracted in src and exercised on
   the instrumented path in graph-read-contracts-test."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [hive-schemas.coverage :as cov]
            [hive-schemas.test :as hst]
            [hive-knowledge.graph.emergence-guard :as g]))

;; =============================================================================
;; Single-tuple projections
;; =============================================================================
;; deftrifecta-from-schema applies the subject to ONE generated value, so a
;; multi-arg fn is wrapped in a 1-arg tuple projection (same idiom as
;; graph-read-contracts-test).

(defn- derive-scope-of [[scopes fallback]] (g/derive-scope scopes fallback))

(defn- covered-of [[members existing overlap]]
  (g/covered-by-existing? members existing overlap))

;; =============================================================================
;; Pure facets
;; =============================================================================

(hst/deftrifecta-from-schema common-ancestor-law
  hive-knowledge.graph.emergence-guard/common-ancestor
  {:in        [:vector {:min 1 :max 4}
               [:enum "hive-mcp/agent" "hive-mcp/swarm" "hive-test"
                      "hive-mcp/agent/deep" "other"]]
   :out       [:maybe :string]
   :rel       (fn [scopes out]
                (if-let [anc (g/common-ancestor scopes)]
                  (and (= out anc)
                       (every? (fn [s]
                                 (let [segs  (str/split (str s) #"[:/]")
                                       asegs (str/split anc #"/")]
                                   (= (take (count asegs) segs) asegs)))
                               scopes))
                  (nil? out)))
   :num-tests 100})

(hst/deftrifecta-from-schema derive-scope-totality-law
  hive-knowledge.graph.emergence-guard-test/derive-scope-of
  {:in        [:tuple
               [:vector {:max 4} [:enum "a" "a/b" "b" "x/y" "x/z"]]
               [:maybe [:enum "fb"]]]
   :out       [:or [:map [:ok :string]] [:map [:error :keyword]]]
   :rel       (fn [[scopes _fallback] out]
                ;; The generator only produces non-nil string members, so the
                ;; fallback substitution and ::no-scope arms are never driven:
                ;; totality is what is checked (ok or one of the named errs),
                ;; plus the exact single-scope and empty-scope answers.
                (let [distinct-scopes (distinct scopes)]
                  (cond
                    (empty? scopes)
                    (= :no-resolvable-scope (:error out))

                    (= 1 (count distinct-scopes))
                    (= {:ok (first distinct-scopes)} out)

                    :else
                    (or (string? (:ok out))
                        (= :mixed-scope (:error out))))))
   :num-tests 100})

(hst/deftrifecta-from-schema covered-by-existing-law
  hive-knowledge.graph.emergence-guard-test/covered-of
  {:in        [:tuple
               [:vector {:max 5} [:enum "a" "b" "c" "d"]]
               [:vector {:max 3} [:vector {:max 5} [:enum "a" "b" "c" "d"]]]
               [:enum 0.0 0.5 1.0]]
   :out       :boolean
   :rel       (fn [[members existing overlap] out]
                (let [cand (set members)
                      hit? (boolean
                            (some (fn [ex]
                                    (let [ex (set ex)
                                          m  (max (count cand) (count ex))]
                                      (and (pos? m)
                                           (>= (/ (double (count (set/intersection cand ex))) m)
                                               overlap))))
                                  existing))]
                  (= out hit?)))
   :num-tests 100})

;; =============================================================================
;; Coverage gate
;; =============================================================================

(cov/deftest-contract-coverage emergence-guard-is-contracted
  {:paths  ["src/hive_knowledge/graph/emergence_guard.clj"]
   :exempt {}})
