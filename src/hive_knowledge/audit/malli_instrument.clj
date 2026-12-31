;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.audit.malli-instrument
  "CARTO-VERIFY Rung 2 — runtime instrument. Turns the malli m/=> spine into a
   RUNTIME contract check: an instrumented fn throws on a wrong-type arg or
   return. The Clojure-host ICompileVerifier's dynamic tier, sibling to the
   Rung-0/1 clj-kondo emitter (malli-kondo-types). Same registry-sourced,
   project-scoped discovery (project-ns-syms) — an ns contributes only after it
   is evaluated in this JVM.

   SHARED-JVM SAFETY (load-bearing): bare `malli.instrument/instrument!` defaults
   :data to the ENTIRE JVM function-schema registry and mutates var roots via
   alter-var-root — it would instrument unrelated fns in the running server.
   Everything here is SCOPED (select-keys by ns) and REVERSIBLE (paired
   unstrument!). Never call bare mi/instrument! / mi/unstrument!."
  (:require [malli.core :as m]
            [malli.instrument :as mi]
            [hive-knowledge.audit.malli-kondo-types :as mkt]))

(defn- scoped-data
  "The {ns {fn schema}} slice of the live function-schema registry for `nses`.
   This IS the scoping mechanism — never hand instrument! the whole registry."
  [nses]
  (select-keys (m/function-schemas) (map symbol nses)))

(defn instrument-nses!
  "Runtime-instrument the m/=> schemas of `nses` (scoped + reversible).
   Loads any ns not already present (m/=> registers only on eval); an already
   loaded ns is left as-is. An instrumented fn throws ExceptionInfo on a
   wrong-type arg/return via malli's -fail!. `:report` overrides that handler.
   Returns {:status :instrumented :nses [ns] :fn-count n}."
  [nses & {:keys [report]}]
  (doseq [n nses] (when-not (find-ns (symbol n)) (require (symbol n))))
  (let [data         (scoped-data nses)
        instrumented (filter some?
                             (mi/instrument! (cond-> {:data data}
                                               report (assoc :report report))))]
    {:status   :instrumented
     :nses     (vec (keys data))
     :fn-count (count instrumented)}))

(defn unstrument-nses!
  "Remove instrumentation from `nses` — restore the original var roots.
   Reversibility is mandatory in the shared server JVM.
   Returns {:status :unstrumented :nses [ns]}."
  [nses]
  (let [data (scoped-data nses)]
    (mi/unstrument! {:data data})
    {:status :unstrumented :nses (vec (keys data))}))

(defn instrument-project!
  "Instrument every m/=>-schema'd ns whose source lives under `project-root`
   — registry-sourced, project-scoped (same discovery as emit-types!)."
  [project-root]
  (instrument-nses! (mkt/project-ns-syms project-root)))

(def ^:private NsNames
  [:sequential [:or :symbol :string]])

(def ^:private Instrumented
  [:map [:status [:= :instrumented]] [:nses [:vector :symbol]] [:fn-count :int]])

(m/=> instrument-nses! [:=> [:cat NsNames [:* :any]] Instrumented])
(m/=> unstrument-nses!
      [:=> [:cat NsNames] [:map [:status [:= :unstrumented]] [:nses [:vector :symbol]]]])
(m/=> instrument-project! [:=> [:cat :string] Instrumented])
