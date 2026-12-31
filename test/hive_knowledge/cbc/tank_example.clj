(ns hive-knowledge.cbc.tank-example
  "A three-state machine: a tank that drains one unit at a time and may stop
   only when it is empty (a declared :terminal). The small second module of
   the trace tests; it shares no id with the outbound example."
  (:require [hive-domain.core :as domain]
            [hive-domain.evidence :as evidence]))

(def ^:private level [:get [:var :state] :level])

(def spec
  {:domain/id :tank/v1
   :domain/version "0.1.0"
   :types {:tank/state [:map {:closed true} [:level [:int {:min 0 :max 2}]]]
           :tank/no-input [:map {:closed true}]}
   :laws {:tank/bounded {:kind :invariant :params {:state :tank/state}
                         :assert [:<= level 2] :targets #{:recife}}
          :tank/drains {:kind :liveness :params {:state :tank/state}
                        :assert [:= level 0] :targets #{:recife}}}
   :machines {:tank/machine
              {:state :tank/state
               :initial {:level 2}
               :invariants [:tank/bounded]
               :liveness [:tank/drains]
               :terminal [:= level 0]
               :transitions
               {:tank/drain {:id :tank/drain :state :tank/state
                             :input :tank/no-input :input-domain [{}]
                             :guard [:> level 0]
                             :updates {:level [:- level 1]}}}}}})

(def artifact (domain/compile-domain spec))

(defn bundle-of
  "The real evidence bundle of the tank with the model-check result `run`
   (nil for none)."
  [run]
  (evidence/bundle artifact (cond-> {:module "tank"}
                              run (assoc :model-checks {:tank/machine run}))))

(def ok-run
  "An unbounded :ok run over the three states, listing both laws."
  {:verdict :ok :distinct-states 3 :laws [:tank/bounded :tank/drains]})

(def requirements {:tank/bounded #{:req/no-overflow} :tank/drains #{:req/empties}})
