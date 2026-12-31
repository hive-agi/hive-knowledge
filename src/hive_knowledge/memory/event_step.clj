;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.memory.event-step
  "Steps this addon hangs on an event the host registers.

   `switched` puts a step behind a switch that is read on every event, so the
   operator can turn it on without a restart. `append!` adds it to the event
   and says so when the event does not exist."
  (:require [hive.events :as ev]
            [malli.core :as m]
            [taoensso.timbre :as log]))

(defn switched
  "STEP (an interceptor) that runs only while ENABLED? (fn of no arguments)
   answers true. It is asked once per event, before the handler, so both halves
   of a step see the same answer."
  [enabled? {:keys [id before after] :as step}]
  (assoc step
         :before (fn [ctx]
                   (let [on? (boolean (enabled?))]
                     (cond-> (assoc-in ctx [::on? id] on?)
                       (and on? before) before)))
         :after  (fn [ctx]
                   (if (and after (get-in ctx [::on? id]))
                     (after ctx)
                     ctx))))

(defn append!
  "Append STEP to the chain of EVENT-ID. Answers :appended, :present when the
   chain already has a step of that id, or :missing, with a warning, when no
   handler is registered for the event and the step is therefore lost."
  [event-id step]
  (cond
    (ev/append-interceptor! event-id step) :appended
    (ev/event-registered? event-id)        :present
    :else (do (log/warn "event step lost: no handler is registered for" event-id
                        "so" (:id step) "was not appended")
              :missing)))

(def Step
  "An interceptor: an :id plus its phase fns."
  [:map
   [:id :keyword]
   [:before {:optional true} ifn?]
   [:after {:optional true} ifn?]])

(m/=> switched [:=> [:cat ifn? Step] Step])
(m/=> append! [:=> [:cat :keyword Step] [:enum :appended :present :missing]])
