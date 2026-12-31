;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.audit.pipeline-test
  "Property-based tests for audit pipeline.

   Properties:
   - P1-totality:          run-audit-pipeline never throws on generated input
   - P-dedup-idempotent:   deduplicate ∘ deduplicate = deduplicate
   - P-rank-stability:     errors before warnings before info
   - P-budget-monotone:    larger budget ⟹ ≥ findings
   - P-budget-ceiling:     enforce-budget output fits within character budget

   Additional structural invariants:
   - P-dedup-count-leq:    dedup never increases count
   - P-rank-preserves-count: ranking is a permutation (no drops)
   - P-enrich-preserves-count: enrichment doesn't add/remove findings
   - P-budget-prefix:      kept findings are input prefix (order-preserving)
   - P-pipeline-count-consistent: finding-count = sum(by-severity vals)
   - P-pipeline-deterministic:    same input → same output"
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-knowledge.audit.pipeline :as pipeline]))

;; =============================================================================
;; Domain Generators — Finding maps
;; =============================================================================

(def gen-severity
  "Generator for valid severity levels."
  (gen/elements [:error :warning :info]))

(def gen-category
  "Generator for audit finding categories."
  (gen/elements [:complexity :big-file :fan-anomaly :dead-code
                 :lint :cycle :layering :impurity :god-ns]))

(def gen-location
  "Generator for finding location maps."
  (gen/let [file    (gen/fmap #(str "ns-" % ".clj") (gen/choose 1 20))
            fn-name (gen/fmap #(str "fn-" %) (gen/choose 1 100))
            ns-name (gen/elements ["my.ns.alpha" "my.ns.beta" "my.ns.gamma"
                                   "my.ns.delta" "my.ns.epsilon"])
            line    (gen/choose 1 500)]
    {:file file :fn fn-name :ns ns-name :line line}))

(def gen-metric
  "Generator for metric maps with bounded numeric values."
  (gen/let [value (gen/double* {:min 0.0 :max 100.0 :NaN? false :infinite? false})]
    {:value value}))

(def gen-finding
  "Generator for a single Finding map matching pipeline contract."
  (gen/let [location gen-location
            category gen-category
            severity gen-severity
            message  gen/string-alphanumeric
            metric   gen-metric]
    {:location location
     :category category
     :severity severity
     :message  message
     :metric   metric}))

(def gen-findings
  "Generator for a vector of findings (0-30)."
  (gen/vector gen-finding 0 30))

(def gen-memory-hit
  "Generator for a single KG memory hit."
  (gen/let [id      (gen/fmap str gen/uuid)
            type    (gen/elements [:note :convention :decision :snippet])
            preview gen/string-alphanumeric]
    {:id id :type type :preview preview}))

(def gen-memory-hits-by-ns
  "Generator for memory-hits-by-ns map {ns-string [hits]}."
  (gen/let [ns-names    (gen/vector
                          (gen/elements ["my.ns.alpha" "my.ns.beta" "my.ns.gamma"
                                         "my.ns.delta" "my.ns.epsilon"])
                          0 3)
            hits-per-ns (gen/vector (gen/vector gen-memory-hit 1 3) (count ns-names))]
    (zipmap ns-names hits-per-ns)))

(def gen-stats
  "Generator for scan statistics map."
  (gen/let [files      (gen/choose 1 100)
            functions  (gen/choose 1 500)
            namespaces (gen/choose 1 50)]
    {:files files :functions functions :namespaces namespaces}))

(def gen-scope-desc
  "Generator for scope description strings."
  (gen/elements ["src/" "test/" "full project" "my.ns.alpha"]))

(def gen-budget
  "Generator for character budgets (above header cost of 200)."
  (gen/choose 300 20000))

;; =============================================================================
;; P1 — Totality: functions never throw on generated input
;; =============================================================================

(defspec P1-run-audit-pipeline-total 200
  (prop/for-all [findings   gen-findings
                 mem-hits   gen-memory-hits-by-ns
                 budget     gen-budget
                 scope-desc gen-scope-desc
                 stats      gen-stats]
    (let [result (pipeline/run-audit-pipeline findings mem-hits budget scope-desc stats)]
      (and (map? result)
           (string? (:report result))
           (nat-int? (:finding-count result))
           (nat-int? (:total-before-budget result))
           (map? (:by-severity result))))))

(defspec P1-deduplicate-total 200
  (prop/for-all [findings gen-findings]
    (vector? (pipeline/deduplicate findings))))

(defspec P1-rank-by-severity-total 200
  (prop/for-all [findings gen-findings]
    (sequential? (pipeline/rank-by-severity findings))))

(defspec P1-enforce-budget-total 200
  (prop/for-all [findings gen-findings
                 budget   gen-budget]
    (vector? (pipeline/enforce-budget findings budget))))

(defspec P1-enrich-with-kg-total 200
  (prop/for-all [findings gen-findings
                 mem-hits gen-memory-hits-by-ns]
    (vector? (pipeline/enrich-with-kg findings mem-hits))))

;; =============================================================================
;; P-dedup — Idempotent: dedup(dedup(x)) = dedup(x)
;; =============================================================================

(defspec P-dedup-idempotent 200
  (prop/for-all [findings gen-findings]
    (let [once  (pipeline/deduplicate findings)
          twice (pipeline/deduplicate once)]
      (and (= (count once) (count twice))
           (= (set twice) (set once))))))

(defspec P-dedup-count-leq 200
  (prop/for-all [findings gen-findings]
    (<= (count (pipeline/deduplicate findings))
        (count findings))))

;; =============================================================================
;; P-rank — Stability: errors before warnings before info
;; =============================================================================

(defspec P-rank-stability 200
  (prop/for-all [findings gen-findings]
    (let [ranked      (pipeline/rank-by-severity findings)
          sev-indices (mapv #(get {:error 0 :warning 1 :info 2} (:severity %) 3)
                            ranked)]
      ;; Severity indices must be non-decreasing (errors ≤ warnings ≤ info)
      (every? (fn [[a b]] (<= a b))
              (partition 2 1 sev-indices)))))

(defspec P-rank-preserves-count 200
  (prop/for-all [findings gen-findings]
    (= (count findings)
       (count (pipeline/rank-by-severity findings)))))

;; =============================================================================
;; P-budget — Monotone: larger budget ⟹ ≥ findings
;; =============================================================================

(defspec P-budget-monotone 200
  (prop/for-all [findings     gen-findings
                 budget-small (gen/choose 300 5000)
                 budget-delta (gen/choose 1 10000)]
    (let [budget-large (+ budget-small budget-delta)
          small-count  (count (pipeline/enforce-budget findings budget-small))
          large-count  (count (pipeline/enforce-budget findings budget-large))]
      (<= small-count large-count))))

;; =============================================================================
;; P-budget — Ceiling: output fits within character budget
;; =============================================================================

(defn- finding-char-cost
  "Mirror of pipeline's private finding-char-cost for property verification."
  [f]
  (+ (count (:message f)) 20))

(defspec P-budget-ceiling 200
  (prop/for-all [findings gen-findings
                 budget   gen-budget]
    (let [kept       (pipeline/enforce-budget findings budget)
          header     200
          total-cost (+ header (reduce + 0 (map finding-char-cost kept)))]
      (<= total-cost budget))))

;; =============================================================================
;; P-budget — Prefix: kept findings are input prefix (order-preserving)
;; =============================================================================

(defspec P-budget-prefix 200
  (prop/for-all [findings gen-findings
                 budget   gen-budget]
    (let [kept (pipeline/enforce-budget findings budget)]
      (= kept (vec (take (count kept) findings))))))

;; =============================================================================
;; P-enrich — Preserves count (enrichment doesn't add/remove findings)
;; =============================================================================

(defspec P-enrich-preserves-count 200
  (prop/for-all [findings gen-findings
                 mem-hits gen-memory-hits-by-ns]
    (= (count findings)
       (count (pipeline/enrich-with-kg findings mem-hits)))))

;; =============================================================================
;; Integration — Pipeline finding-count consistent with by-severity
;; =============================================================================

(defspec P-pipeline-count-consistent 100
  (prop/for-all [findings   gen-findings
                 mem-hits   gen-memory-hits-by-ns
                 budget     gen-budget
                 scope-desc gen-scope-desc
                 stats      gen-stats]
    (let [{:keys [finding-count by-severity]}
          (pipeline/run-audit-pipeline findings mem-hits budget scope-desc stats)]
      ;; finding-count must equal sum of by-severity values
      (= finding-count
         (reduce + 0 (vals by-severity))))))

;; =============================================================================
;; Determinism — Same input → same output
;; =============================================================================

(defspec P-pipeline-deterministic 100
  (prop/for-all [findings   gen-findings
                 mem-hits   gen-memory-hits-by-ns
                 budget     gen-budget
                 scope-desc gen-scope-desc
                 stats      gen-stats]
    (= (pipeline/run-audit-pipeline findings mem-hits budget scope-desc stats)
       (pipeline/run-audit-pipeline findings mem-hits budget scope-desc stats))))

;; =============================================================================
;; Edge Case Tests — Concrete examples for boundary conditions
;; =============================================================================

(deftest empty-findings-test
  (testing "Pipeline handles empty findings gracefully"
    (let [result (pipeline/run-audit-pipeline [] {} 5000 "test" {:files 1 :functions 0 :namespaces 1})]
      (is (= 0 (:finding-count result)))
      (is (= {} (:by-severity result)))
      (is (string? (:report result))))))

(deftest dedup-keeps-highest-severity-test
  (testing "Dedup keeps :error over :warning over :info for same location+category"
    (let [base {:location {:file "a.clj" :fn "f" :ns "my.ns"} :category :complexity :message "msg"}
          findings [(assoc base :severity :info)
                    (assoc base :severity :error)
                    (assoc base :severity :warning)]
          result (pipeline/deduplicate findings)]
      (is (= 1 (count result)))
      (is (= :error (:severity (first result)))))))

(deftest budget-zero-findings-on-tiny-budget-test
  (testing "Tiny budget (below header cost) yields zero findings"
    (let [findings [{:location {:file "a.clj" :fn "f" :ns "ns" :line 1}
                     :category :lint :severity :error :message "err"
                     :metric {:value 1.0}}]
          ;; Budget 100 is below header cost of 200, so no findings can fit
          result (pipeline/enforce-budget findings 100)]
      (is (empty? result)))))

(deftest rank-stability-concrete-test
  (testing "Errors sort before warnings sort before info"
    (let [findings [{:severity :info    :message "i" :metric {:value 1.0}
                     :location {:file "a" :fn "f"} :category :lint}
                    {:severity :error   :message "e" :metric {:value 1.0}
                     :location {:file "b" :fn "g"} :category :lint}
                    {:severity :warning :message "w" :metric {:value 1.0}
                     :location {:file "c" :fn "h"} :category :lint}]
          ranked (pipeline/rank-by-severity findings)]
      (is (= [:error :warning :info] (mapv :severity ranked))))))
