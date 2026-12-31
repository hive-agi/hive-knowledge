;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.kg-vcs-facets-test
  "Facet for graph.kg-vcs/suggest-branch-name, the one pure fn in the
   namespace. Everything else drives the yggdrasil/replikativ versioning
   host or the shared ling-systems atom; those are contracted in src and
   exercised by host-integration tests, not here."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-schemas.coverage :as cov]
            [hive-schemas.test :as hst]
            [hive-knowledge.graph.kg-vcs :as kg-vcs]))

(def ^:private GenInput
  [:map
   [:task-title {:optional true} [:maybe :string]]
   [:agent-id {:optional true} [:maybe :string]]
   [:scope {:optional true} [:maybe :string]]])

(hst/deftrifecta-from-schema suggest-branch-name-law
  hive-knowledge.graph.kg-vcs/suggest-branch-name
  {:in        [:cat GenInput]
   :out       [:map [:suggested-name [:string {:min 1}]] [:alternatives [:vector :string]]]
   :rel       (fn [[in] out]
                (let [;; exact model of the subject's private `clean` helper
                      clean (fn [s]
                              (when s
                                (-> s
                                    str/lower-case
                                    (str/replace #"[^a-z0-9\s-]" "")
                                    str/trim
                                    (str/replace #"\s+" "-")
                                    (->> (take 40) (apply str)))))
                      base (let [c (clean (:task-title in))]
                             (if (seq c) c "task"))
                      prefix (when-let [a (:agent-id in)]
                               (str (clean (str a)) "/"))
                      n (:suggested-name out)
                      alts (:alternatives out)]
                  (and
                   ;; the primary name is the modeled prefix + base
                   (= (str (or prefix "") base) n)
                   ;; and is always non-empty
                   (seq n)
                   ;; and is always branch-safe: lowercase, no whitespace,
                   ;; only [a-z0-9/-]
                   (nil? (re-find #"[A-Z\s]" n))
                   (nil? (re-find #"[^a-z0-9/-]" n))
                   ;; the two timestamped/exp alternatives are always present
                   (<= 2 (count alts))
                   (every? string? alts))))
   :num-tests 100})

(deftest suggest-branch-name-non-empty-fallback-test
  (testing "nil title falls back to a non-empty name"
    (let [{:keys [suggested-name alternatives]}
          (kg-vcs/suggest-branch-name {:task-title nil})]
      (is (seq suggested-name))
      (is (every? seq alternatives))))
  (testing "blank title falls back to a non-empty name"
    (let [{:keys [suggested-name alternatives]}
          (kg-vcs/suggest-branch-name {:task-title ""})]
      (is (seq suggested-name))
      (is (every? seq alternatives))))
  (testing "symbol-only title cleans to empty and falls back"
    (let [{:keys [suggested-name alternatives]}
          (kg-vcs/suggest-branch-name {:task-title "!!! ***"})]
      (is (seq suggested-name))
      (is (every? seq alternatives))))
  (testing "whitespace-only title falls back"
    (is (seq (:suggested-name
              (kg-vcs/suggest-branch-name {:task-title "   "})))))
  (testing "a real title is still used"
    (is (= "fix-auth-bug"
           (:suggested-name
            (kg-vcs/suggest-branch-name {:task-title "Fix auth bug"}))))))

(cov/deftest-contract-coverage kg-vcs-pure-is-contracted
  {:paths  ["src/hive_knowledge/graph/kg_vcs.clj"]
   :exempt {'hive-knowledge.graph.kg-vcs/merge-ling!
            "yggdrasil merge + ling-systems atom; host-bound"
            'hive-knowledge.graph.kg-vcs/branch-for-ling!
            "creates a versioning branch and mutates ling-systems"
            'hive-knowledge.graph.kg-vcs/ling-merge-strategy
            "reads versioning conflicts over the host store"
            'hive-knowledge.graph.kg-vcs/find-merge-candidates
            "host KG reads via digest"
            'hive-knowledge.graph.kg-vcs/post-merge-enrichment
            "host KG writes via digest"
            'hive-knowledge.graph.kg-vcs/enrich-snapshot-meta
            "host KG reads via digest"
            'hive-knowledge.graph.kg-vcs/should-snapshot?
            "reads the shared last-snapshot-time atom + host deltas"
            'hive-knowledge.graph.kg-vcs/checkout-ling
            "versioning host call"
            'hive-knowledge.graph.kg-vcs/ling-branch-info
            "reads ling-systems atom"
            'hive-knowledge.graph.kg-vcs/record-snapshot!
            "versioning host call + atom mutation"
            'hive-knowledge.graph.kg-vcs/incremental-diff
            "versioning host call"
            'hive-knowledge.graph.kg-vcs/cleanup-ling!
            "versioning host call + atom mutation"
            'hive-knowledge.graph.kg-vcs/all-ling-branches
            "reads ling-systems atom"}})
