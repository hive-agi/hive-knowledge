;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.synth.budget
  "Measured per-loop cost budget for the synth schedule.

   A loop appears in `measured` IFF its wall clock has been measured at
   KG scale. Absence is the whole point: `schedulable?` is false for
   anything not listed, and the scheduler fires nothing else. An
   unmeasured loop has no budget to guess at.

   Entry:
     :cost-ms   measured wall clock, 1M arcs / 235k nodes
     :budget-ms ceiling for one run; a run exceeding it suspends the loop
     :period-ms firing interval
     :opts      options the schedule pins for this loop
     :measured  what the :cost-ms was measured on

   :budget-ms carries roughly 3x headroom over :cost-ms because the
   measurement graph is synthetic; the real KG's degree distribution is
   its own, and a budget that the real store trips on the first tick is
   worse than no schedule at all."
  (:require [hive-dsl.result :as r]
            [malli.core :as m]))

(def ^:const measurement-basis
  "1M arcs / 235k nodes, skewed synthetic graph, 2026-09-07")

(def measured
  {:hits        {:cost-ms 1111 :budget-ms  6000 :period-ms  900000 :opts {}}
   :kcore       {:cost-ms  842 :budget-ms  6000 :period-ms  900000 :opts {}}
   :triangle    {:cost-ms 1057 :budget-ms  6000 :period-ms  900000 :opts {}}
   :communities {:cost-ms 4452 :budget-ms 20000 :period-ms 1800000 :opts {}}
   :betweenness {:cost-ms 9348 :budget-ms 30000 :period-ms 3600000
                 :opts {:samples 512 :parallelism 4}}})

(def ^:const unmeasured
  "Loops that exist but carry no measurement, and so are never scheduled."
  #{:conductance :contradictions :gaps})

(defn schedulable?
  [loop-name]
  (contains? measured loop-name))

(defn entry
  "Budget entry for `loop-name`, or an err naming why it is not schedulable."
  [loop-name]
  (if-let [e (get measured loop-name)]
    (r/ok e)
    (r/err :budget/unmeasured
           {:loop      loop-name
            :known     (set (keys measured))
            :unmeasured unmeasured})))

(defn total-cost-ms
  "Sum of every scheduled loop's budget — the capacity one tick can demand
   if every loop fires together."
  []
  (reduce + 0 (map :budget-ms (vals measured))))

(def BudgetEntry
  "One measured loop's budget (see the ns docstring)."
  [:map [:cost-ms pos-int?] [:budget-ms pos-int?] [:period-ms pos-int?] [:opts :map]])

(def ^:private LoopName
  [:keyword {:gen/elements [:hits :kcore :triangle :communities :betweenness :gaps :conductance :nope]}])

(m/=> schedulable? [:=> [:cat :any] :boolean])
(m/=> entry [:=> [:cat LoopName]
             [:or [:map [:ok BudgetEntry]]
              [:map [:error [:= :budget/unmeasured]] [:loop :any]
               [:known [:set :keyword]] [:unmeasured [:set :keyword]]]]])
(m/=> total-cost-ms [:=> [:cat] pos-int?])
