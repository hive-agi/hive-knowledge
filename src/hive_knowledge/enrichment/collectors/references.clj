;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.enrichment.collectors.references
  "ACL: clj-kondo analysis -> L1Facts call-site fragment.

   Given forms from the structural collector, finds callers and callees of
   key functions through the `callers` and `calls` commands of the host's
   analysis composite (clj-kondo-mcp contributes them), run over the seed's
   first path.

   IO boundary: the analysis composite (hive-knowledge.host.analysis).
   Degradation: returns [] when the composite has no such command or the
   seed names no path, and the miss is counted
   (hive-knowledge.host.degrade), never reported as zero call sites found."
  (:require [hive-knowledge.enrichment.data :as data]
            [hive-knowledge.host.analysis :as analysis]
            [hive-knowledge.host.degrade :as degrade]
            [taoensso.timbre :as log]
            [malli.core :as m]))

;; =============================================================================
;; Call-Site Collection
;; =============================================================================

(defn- extract-key-symbols
  "Extract key function symbols from L1 forms for call-site analysis.
   Picks public defns, sorted by complexity desc, limited to top N."
  [forms max-symbols]
  (->> forms
       (filter #(= "defn" (str (some-> (:type %) name))))
       (remove :private?)
       (sort-by #(get-in % [:complexity :total] 0) >)
       (take max-symbols)
       (keep (fn [form]
               (when-let [ns-name (:ns form)]
                 {:ns (str ns-name)
                  :name (str (:name form))})))
       vec))

(defn- query-callers
  "Who calls `ns-name`/`fn-name` under `path`. Vec of call-site maps."
  [path ns-name fn-name]
  (mapv (fn [c]
          {:caller (str (:from c) "/" (:from-var c))
           :callee (str ns-name "/" fn-name)
           :file   (:filename c)
           :line   (:row c)})
        (:callers (analysis/run "callers" {:path path :ns ns-name :var_name fn-name}))))

(defn- query-calls
  "What `ns-name`/`fn-name` calls under `path`. Vec of call-site maps."
  [path ns-name fn-name]
  (mapv (fn [c]
          {:caller (str ns-name "/" fn-name)
           :callee (str (:to c) "/" (:name c))
           :file   (:filename c)
           :line   (:row c)})
        (:calls (analysis/run "calls" {:path path :ns ns-name :var_name fn-name}))))

;; =============================================================================
;; Public API
;; =============================================================================

(defn collect-references
  "Collect call-site graph for key forms from L1 structural data.

   Pipeline:
   1. Extract key public defns from L1 forms (top by complexity)
   2. For each, query callers + callees through the analysis composite
   3. Assemble call-sites into L1Facts fragment shape

   Input:  Seed map, L1Facts (for :forms)
   Output: vec of call-site maps [{:caller :callee :file :line}]
           [] when there is nothing to ask, or no analysis (counted)"
  [seed l1-forms]
  (let [max-symbols (min 10 (max 3 (quot (data/seed->form-limit seed) 20)))
        key-syms    (extract-key-symbols (:forms l1-forms) max-symbols)
        path        (first (:paths seed))]
    (cond
      (empty? key-syms) []

      (nil? path)
      (do (degrade/record! :analysis/no-path) [])

      :else
      (let [call-sites (->> key-syms
                            (mapcat (fn [{:keys [ns name]}]
                                      (concat (query-callers path ns name)
                                              (query-calls path ns name))))
                            (group-by (juxt :caller :callee))
                            vals
                            (map first)
                            vec)]
        (log/debug "references collector:" (count key-syms) "symbols ->"
                   (count call-sites) "call-sites")
        call-sites))))

(m/=> collect-references [:=> [:cat :any :any] [:vector :map]])
