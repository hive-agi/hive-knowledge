;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.audit.malli-generative-check
  "CARTO-VERIFY Rung 4 — generative contract tests. Drives the malli m/=> spine
   as a GENERATOR: for each function schema malli generates inputs, CALLS the fn,
   and validates the result against the return schema — catching outputs that
   violate the contract for inputs a real call never happened to hit (Rung 2
   instrument only fires on live calls). Sibling to the Rung-0/1 clj-kondo emitter
   (malli-kondo-types) and the Rung-2 instrument (malli-instrument); same
   registry-sourced, project-scoped discovery (project-ns-syms).

   PURITY IS LOAD-BEARING: malli.instrument/check INVOKES each fn on randomly
   generated inputs. Generatively checking an EFFECTFUL fn (one that writes files,
   mutates state, or hits the network) EXECUTES those effects on arbitrary inputs.
   So the surface is scoped BOTH by ns AND (via :only) by fn, ships as a deliberate
   LIBRARY capability (never an always-on MCP verb), and the CALLER is responsible
   for restricting the set to PURE fns."
  (:require [malli.core :as m]
            [malli.instrument :as mi]
            [hive-knowledge.audit.malli-kondo-types :as mkt]))

(defn- scoped-data
  "The {ns {fn schema}} registry slice for `nses`, optionally narrowed to `only`
   (a coll of fn symbols) so effectful siblings are never generated-and-called.
   This double scoping IS the safety mechanism — never hand check the whole registry."
  [nses only]
  (let [by-ns (select-keys (m/function-schemas) (map symbol nses))]
    (if (seq only)
      (let [want (set (map symbol only))]
        (into {} (map (fn [[n fns]] [n (select-keys fns want)])) by-ns))
      by-ns)))

(defn check-nses!
  "Generatively contract-check the m/=> schemas of `nses` (scoped + pure-only).
   Loads any ns not already present (m/=> registers only on eval). Restrict to
   PURE fns with :only (a coll of fn symbols) — check INVOKES each fn on generated
   inputs. Returns
     {:status :checked :nses [ns] :checked-fn-count n :pass? bool
      :failures {ns/fn explanation}}
   where :failures is malli's per-fn explanation map (empty => every contract held
   across generated inputs)."
  [nses & {:keys [only]}]
  (doseq [n nses] (when-not (find-ns (symbol n)) (require (symbol n))))
  (let [data     (scoped-data nses only)
        fn-count (reduce + 0 (map count (vals data)))
        failures (or (mi/check {:data data}) {})]
    {:status           :checked
     :nses             (vec (keys data))
     :checked-fn-count fn-count
     :pass?            (empty? failures)
     :failures         failures}))

(defn check-project!
  "Generatively check every m/=>-schema'd ns under `project-root`. DANGER: with no
   :only filter every schema'd fn is invoked on generated inputs — use only when the
   project's whole m/=> surface is pure. Prefer check-nses! with :only otherwise."
  [project-root & {:keys [only]}]
  (check-nses! (mkt/project-ns-syms project-root) :only only))

(def ^:private NsNames
  [:sequential [:or :symbol :string]])

(m/=> check-nses!
      [:=> [:cat NsNames [:* :any]]
       [:map [:status [:= :checked]] [:nses [:vector :symbol]]
        [:checked-fn-count :int] [:pass? :boolean] [:failures :map]]])

(m/=> check-project!
      [:=> [:cat :string [:* :any]]
       [:map [:status [:= :checked]] [:nses [:vector :symbol]]
        [:checked-fn-count :int] [:pass? :boolean] [:failures :map]]])
