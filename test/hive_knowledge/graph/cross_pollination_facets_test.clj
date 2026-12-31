;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.cross-pollination-facets-test
  "Trifecta facets for the pure cross-pollination scoring fns in
   graph.cross-pollination: score / candidacy / promotion tiers over
   scope: and ling: tags. All pure, no host KG."
  (:require [hive-schemas.coverage :as cov]
            [hive-schemas.test :as hst]
            [hive-knowledge.graph.cross-pollination :as xpoll]))

;; =============================================================================
;; Generator vocabulary
;; =============================================================================

(def ^:private GenTags
  "Small tag universe so scope:/ling: prefixes collide often enough to
   reach every promotion branch. xpoll:project: tags are what project
   cross-pollination counts; scope: tags are visibility and must not count."
  [:vector
   [:or :int
    [:enum "scope:a" "scope:b" "scope:c" "scope:d" "scope:e"
           "xpoll:project:a" "xpoll:project:b" "xpoll:project:c"
           "xpoll:project:d" "xpoll:project:e"
           "ling:x" "ling:y" "ling:z"
           "kanban" "note"]]])

(def ^:private GenEntry
  [:map
   [:tags GenTags]
   [:duration {:optional true} [:enum "ephemeral" "short" "medium" "long" "permanent"]]
   [:type {:optional true} [:enum "note" "axiom" "decision" "snippet"]]])

(defn- xpoll-projects
  "Oracle: number of distinct project ids named by xpoll:project: tags."
  [entry]
  (->> (:tags entry)
       (filter #(and (string? %) (.startsWith ^String % "xpoll:project:")))
       distinct
       count))

;; =============================================================================
;; Trifectas
;; =============================================================================

(hst/deftrifecta-from-schema cross-pollination-score-law
  hive-knowledge.graph.cross-pollination/cross-pollination-score
  {:in        [:cat GenEntry]
   :out       :double
   :rel       (fn [[entry] out]
                (let [n (xpoll-projects entry)]
                  (and (= (* 3.0 n) out)
                       (<= 0.0 out))))
   :num-tests 100})

(hst/deftrifecta-from-schema cross-pollination-candidate-law
  hive-knowledge.graph.cross-pollination/cross-pollination-candidate?
  {:in        [:cat GenEntry]
   :out       :boolean
   :rel       (fn [[entry] out]
                (let [n (xpoll-projects entry)
                      expected (and (>= n 2)
                                    (not= (:duration entry) "permanent")
                                    (not= (:type entry) "axiom"))]
                  (= (boolean expected) out)))
   :num-tests 100})

(hst/deftrifecta-from-schema promotion-tiers-law
  hive-knowledge.graph.cross-pollination/cross-pollination-promotion-tiers
  {:in        [:cat GenEntry]
   :out       [:int {:min 0 :max 4}]
   :rel       (fn [[entry] out]
                (let [n (xpoll-projects entry)
                      expected (cond (>= n 4) 4 (>= n 3) 2 (>= n 2) 1 :else 0)]
                  (= expected out)))
   :num-tests 100})

(hst/deftrifecta-from-schema cross-branch-score-law
  hive-knowledge.graph.cross-pollination/cross-branch-score
  {:in        [:cat GenEntry]
   :out       :double
   :rel       (fn [[entry] out]
                (let [n (count (filter #(and (string? %) (.startsWith ^String % "ling:"))
                                       (:tags entry)))
                      expected (* 3.0 n 0.7)]
                  ;; float multiplication in a different order: compare to 1e-9
                  (and (< (Math/abs ^double (- expected out)) 1e-9)
                       (<= 0.0 out))))
   :num-tests 100})

(hst/deftrifecta-from-schema cross-branch-candidate-law
  hive-knowledge.graph.cross-pollination/cross-branch-candidate?
  {:in        [:cat GenEntry]
   :out       :boolean
   :rel       (fn [[entry] out]
                (let [n (count (filter #(and (string? %) (.startsWith ^String % "ling:"))
                                       (:tags entry)))
                      expected (and (>= n 2)
                                    (not= (:duration entry) "permanent")
                                    (not= (:type entry) "axiom"))]
                  (= (boolean expected) out)))
   :num-tests 100})

;; =============================================================================
;; Coverage gate
;; =============================================================================

(cov/deftest-contract-coverage cross-pollination-is-contracted
  {:paths  ["src/hive_knowledge/graph/cross_pollination.clj"]
   :exempt {}})
