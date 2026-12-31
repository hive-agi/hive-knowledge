;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.synth.loop-conductance
  "ISynthLoop: backfill conductance phi onto :kg-synthetic/conductance.

   Missing-only semantics: each run scores ONLY synthetics that have no
   stored :kg-synthetic/conductance (pass {:rescore-all? true} in opts to
   bypass the filter and rescore everything).

   Persistence goes through synthetic-quality/backfill! (kg-connection
   transact on :kg-synthetic/id upserts — norm 101 uniqueness), NOT through
   IKgWriter: the target attr lives in the :kg-synthetic/* namespace, which
   the destructive-guarded writer (:synth/* only) would refuse.

   Downstream consumer: catchup insights filter (GAV2-X.3) drops synthetics
   whose phi exceeds the threshold; unscored synthetics pass through."
  (:require [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-knowledge.graph.synthetic-quality :as quality]
            [hive-dsl.result :as r]
            [taoensso.timbre :as log]
            [malli.core :as m]
            [hive-knowledge.graph-algos.synth.schema :as s]))

(def ^:const loop-name :conductance)

(def conductance-store
  "Last-run summary: {:scored n :skipped n :persisted n} or nil before
   the first run (mirrors sibling loop stores)."
  (atom nil))

(defn last-run
  "Summary of the most recent run, or nil."
  []
  @conductance-store)

(defn- safe-resolve
  [sym]
  (try (requiring-resolve sym)
       (catch Exception e
         (log/debug "resolve failed:" sym (.getMessage e))
         nil)))

(defn- resolve-synthetics
  "All synthetic nodes via graph.synthetic/get-all-synthetics — same
   requiring-resolve decoupling pattern backfill! uses for its tx-fn.
   Returns nil when the KG path is unavailable (vs [] = genuinely none)."
  []
  (when-let [get-all (safe-resolve 'hive-knowledge.graph.synthetic/get-all-synthetics)]
    (r/rescue nil (vec (get-all)))))

(defn- missing-conductance
  [synthetics]
  (filterv #(nil? (:kg-synthetic/conductance %)) synthetics))

(defrecord ConductanceLoop [reader weights]
  p/ISynthLoop
  (-loop-name [_] loop-name)
  (-run [_ snapshot opts]
    (let [synthetics (resolve-synthetics)]
      (if (nil? synthetics)
        (r/err :conductance/synthetics-unavailable
               {:hint "hive-knowledge.graph.synthetic/get-all-synthetics not resolvable or KG connection down"})
        (let [targets (if (:rescore-all? opts)
                        synthetics
                        (missing-conductance synthetics))
              already (- (count synthetics) (count targets))]
          (if (empty? targets)
            (let [summary {:loop loop-name :scored 0 :skipped (count synthetics)}]
              (reset! conductance-store summary)
              (r/ok summary))
            (let [edges  (p/-edges reader snapshot)
                  result (quality/backfill! edges (partial p/-weight weights) targets)]
              (if (r/err? result)
                result
                (let [{:keys [scored skipped persisted]} (:ok result)
                      summary {:loop      loop-name
                               :scored    scored
                               :persisted (or persisted 0)
                               :skipped   (+ already (or skipped 0))}]
                  (reset! conductance-store summary)
                  (r/ok summary))))))))))

(defn make-loop
  "Build a ConductanceLoop. 1-arity takes an opts map forwarded to
   make-default-weights ({:weights {...} :cuts #{...}}) — NOT a writer or
   shouter (persistence rides backfill!'s own transact path)."
  ([] (->ConductanceLoop (adapters/make-default-reader)
                         (adapters/make-default-weights)))
  ([opts] (->ConductanceLoop (adapters/make-default-reader)
                             (adapters/make-default-weights (or opts {})))))

(m/=> last-run [:=> [:cat] [:maybe [:map [:loop [:= loop-name]] [:scored nat-int?] [:skipped nat-int?]
                                      [:persisted {:optional true} nat-int?]]]])
(m/=> make-loop [:function [:=> [:cat] s/SynthLoop]
                 [:=> [:cat [:maybe [:map [:weights {:optional true} [:map-of :keyword number?]]
                                     [:cuts {:optional true} [:set :keyword]]]]]
                  s/SynthLoop]])