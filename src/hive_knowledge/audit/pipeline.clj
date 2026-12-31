;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.audit.pipeline
  "Pure audit pipeline: [Finding] -> ranked, budgeted health report.

   Steps:
   1. deduplicate     — remove overlapping findings (same location+category)
   2. rank-by-severity — :error > :warning > :info, then by metric distance
   3. enrich-with-kg   — attach related memory entries (pre-fetched)
   4. enforce-budget   — truncate to character budget
   5. format-report    — render to structured markdown report"
  (:require [clojure.string :as str]
            [malli.core :as m]))

;; =============================================================================
;; Constants
;; =============================================================================

(def ^:const default-budget 5000)

(def ^:private severity-order {:error 0 :warning 1 :info 2})

;; =============================================================================
;; Pipeline Steps (all pure)
;; =============================================================================

(defn deduplicate
  "Remove findings that overlap on same location+category. Keep highest severity."
  [findings]
  (->> findings
       (group-by (fn [f] [(get-in f [:location :file])
                          (get-in f [:location :fn])
                          (:category f)]))
       vals
       (map (fn [group]
              (apply min-key
                     (fn [f] (get severity-order (:severity f) 3))
                     group)))
       vec))

(defn rank-by-severity
  "Sort findings: errors first, then warnings, then info.
   Within same severity, sort by metric distance from threshold (worst first)."
  [findings]
  (sort-by (fn [f]
             [(get severity-order (:severity f) 3)
              (- (or (some-> f :metric :value) 0))])
           findings))

(defn enrich-with-kg
  "Attach related memory entries to findings.
   memory-hits-by-ns: {ns-str [{:id str :type kw :preview str}]}"
  [findings memory-hits-by-ns]
  (if (empty? memory-hits-by-ns)
    findings
    (mapv (fn [f]
            (let [ns-name (get-in f [:location :ns])
                  hits    (get memory-hits-by-ns ns-name)]
              (if (seq hits)
                (assoc f :related-kg hits)
                f)))
          findings)))

(defn- finding-char-cost
  "Estimate character cost of rendering a single finding."
  [f]
  (+ (count (:message f)) 20)) ;; prefix + category tag + line ref

(defn enforce-budget
  "Truncate findings to fit within character budget.
   Preserves top-severity findings, drops info first."
  [findings budget]
  (let [budget (or budget default-budget)
        header-cost 200] ;; approx header + section headers
    (loop [remaining findings
           kept      []
           chars     header-cost]
      (if (empty? remaining)
        kept
        (let [f    (first remaining)
              cost (finding-char-cost f)]
          (if (> (+ chars cost) budget)
            kept ;; budget exceeded — stop
            (recur (rest remaining)
                   (conj kept f)
                   (+ chars cost))))))))

;; =============================================================================
;; Report Formatting
;; =============================================================================

(defn- format-finding-line
  "Render a single finding as a markdown list item."
  [f]
  (let [cat  (name (:category f))
        msg  (:message f)
        line (get-in f [:location :line])]
    (str "- [" cat "] " msg
         (when line (str " [line:" line "]")))))

(defn- format-section
  "Render a severity section if it has findings."
  [label findings]
  (when (seq findings)
    (str "### " label " (" (count findings) ")\n"
         (str/join "\n" (map format-finding-line findings))
         "\n")))

(defn- format-kg-section
  "Render KG context section from findings that have related-kg."
  [findings]
  (let [all-kg (->> findings
                    (mapcat :related-kg)
                    (distinct)
                    (take 5))]
    (when (seq all-kg)
      (str "### Related Knowledge\n"
           (str/join "\n"
                     (map (fn [{:keys [type preview]}]
                            (str "- " (when type (str (name type) ": "))
                                 (or preview "(no preview)")))
                          all-kg))
           "\n"))))

(defn format-report
  "Render findings into a structured health report string."
  [findings scope-desc stats]
  (let [{:keys [files functions namespaces]} stats
        by-sev  (group-by :severity findings)
        errors  (get by-sev :error [])
        warns   (get by-sev :warning [])
        infos   (get by-sev :info [])
        sections (remove nil?
                         [(str "## Health Report: " scope-desc "\n"
                               "Scanned: " (or files "?") " files, "
                               (or functions "?") " functions, "
                               (or namespaces "?") " namespaces\n")
                          (format-section "Errors" errors)
                          (format-section "Warnings" warns)
                          (format-section "Info" infos)
                          (format-kg-section findings)])]
    (str/join "\n" sections)))

;; =============================================================================
;; Main Pipeline
;; =============================================================================

(defn run-audit-pipeline
  "Main pure pipeline: findings + context -> report.

   Input:  all-findings (vec of Finding), memory-hits-by-ns, budget, scope-desc, stats
   Output: {:report str, :finding-count int, :by-severity {:error N :warning N :info N}}"
  [all-findings memory-hits-by-ns budget scope-desc stats]
  (let [merged   (deduplicate all-findings)
        ranked   (rank-by-severity merged)
        enriched (enrich-with-kg ranked memory-hits-by-ns)
        budgeted (enforce-budget enriched (or budget default-budget))
        report   (format-report budgeted scope-desc stats)
        by-sev   (frequencies (map :severity budgeted))]
    {:report        report
     :finding-count (count budgeted)
     :total-before-budget (count merged)
     :by-severity   by-sev}))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private Finding
  [:map [:severity {:optional true} [:maybe :keyword]]
   [:category {:optional true} :keyword]
   [:message {:optional true} [:maybe :string]]
   [:location {:optional true} [:maybe :map]]
   [:metric {:optional true} [:maybe [:map [:value {:optional true} [:maybe number?]]]]]])

(def ^:private MemoryHits
  [:maybe [:map-of :string [:sequential :map]]])

(def ^:private Stats
  [:maybe [:map [:files {:optional true} :any]
           [:functions {:optional true} :any]
           [:namespaces {:optional true} :any]]])

(m/=> deduplicate [:=> [:cat [:sequential Finding]] [:vector Finding]])
(m/=> rank-by-severity [:=> [:cat [:sequential Finding]] [:sequential Finding]])
(m/=> enrich-with-kg [:=> [:cat [:sequential Finding] MemoryHits] [:sequential Finding]])
(m/=> enforce-budget [:=> [:cat [:sequential Finding] [:maybe number?]] [:vector Finding]])
(m/=> format-report [:=> [:cat [:sequential Finding] :any Stats] :string])
(m/=> run-audit-pipeline
      [:=> [:cat [:sequential Finding] MemoryHits [:maybe number?] :any Stats]
       [:map [:report :string] [:finding-count :int] [:total-before-budget :int]
        [:by-severity [:map-of [:maybe :keyword] :int]]]])
