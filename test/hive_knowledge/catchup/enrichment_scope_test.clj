;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.catchup.enrichment-scope-test
  "HCR scope-gate contract for catchup/search enrichment: enrichment must be
   strictly top-down (self + ancestors + descendants + global) and MUST NOT
   spill cross-workspace or sibling memories into an unrelated session.

   Regression: 2026-07-12 a hive-knowledge session's enrichment surfaced
   scope:project:till decisions/conventions whose :project-id was mis-set to
   \"hive-knowledge\" — the :project-id fallback let them pierce. The gate is a
   STRICT tag match, so mis-scoped entries are dropped."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-knowledge.catchup.enrichment :as enr]))

(def ^:private in-scope? #'enr/entry-in-scope?)
(def ^:private gate-entries #'enr/gate-entries)

;; Visible top-down HCR set for a hive-knowledge session.
(def hk-tags #{"scope:global" "scope:project:hive" "scope:project:hive-knowledge"})

(deftest entry-in-scope?-hierarchy
  (testing "self + ancestor + global scope tags are visible"
    (is (in-scope? hk-tags {:id "a" :tags ["scope:project:hive-knowledge"]}))
    (is (in-scope? hk-tags {:id "b" :tags ["scope:project:hive"]}))
    (is (in-scope? hk-tags {:id "c" :tags ["scope:global"]})))
  (testing "entries with no scope:project:* tag are global-by-convention → pass"
    (is (in-scope? hk-tags {:id "d" :tags ["milvus" "root-cause"]}))
    (is (in-scope? hk-tags {:id "e" :tags []}))
    (is (in-scope? hk-tags {:id "f"})))
  (testing "cross-workspace and sibling scopes are dropped"
    (is (not (in-scope? hk-tags {:id "g" :tags ["scope:project:till"]})))
    (is (not (in-scope? hk-tags {:id "h" :tags ["scope:project:bookstore"]})))
    (is (not (in-scope? hk-tags {:id "i" :tags ["scope:project:hive-mcp"]}))
        "hive-mcp is a sibling of hive-knowledge — HCR is strictly top-down, no siblings")))

(deftest entry-in-scope?-strict-no-project-id-pierce
  (testing "mis-scoped entry (:project-id says visible, tag says foreign) is DROPPED"
    (is (not (in-scope? hk-tags {:id "j"
                                 :project-id "hive-knowledge"
                                 :tags ["scope:project:till" "firebird"]}))
        "strict tag match — the :project-id fallback must not pierce")))

(deftest gate-entries-filters-collection
  (let [entries [{:id "keep-hk" :tags ["scope:project:hive-knowledge"]}
                 {:id "keep-hive" :tags ["scope:project:hive"]}
                 {:id "keep-global" :tags ["scope:global"]}
                 {:id "keep-untagged" :tags ["misc"]}
                 {:id "drop-till" :project-id "hive-knowledge" :tags ["scope:project:till"]}
                 {:id "drop-bookstore" :tags ["scope:project:bookstore"]}
                 {:id "drop-sibling" :tags ["scope:project:hive-mcp"]}]
        kept (set (map :id (gate-entries hk-tags entries)))]
    (testing "hierarchy + global + untagged survive"
      (is (= #{"keep-hk" "keep-hive" "keep-global" "keep-untagged"} kept)))
    (testing "no cross-workspace or sibling leak"
      (is (not (contains? kept "drop-till")))
      (is (not (contains? kept "drop-bookstore")))
      (is (not (contains? kept "drop-sibling"))))))

(deftest gate-entries-nil-scope-is-identity
  (testing "nil/empty scope-tags (global/unscoped session) → no gating"
    (let [entries [{:id "a" :tags ["scope:project:till"]}
                   {:id "b" :tags ["scope:project:hive"]}]]
      (is (= 2 (count (gate-entries nil entries))))
      (is (= 2 (count (gate-entries #{} entries)))))))
