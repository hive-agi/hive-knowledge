;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.agent-judge
  "Who a GuardEvent comes from, for rules that hold for a spawned agent (a
   ling) and not for the coordinator or a human session.

     ling-marked?   the event carries a ling marker a harness stamped
     judged-agent?  the event is from an agent the allow pattern does not
                    exempt; ling markers without an id fail CLOSED

   Pure and total."
  (:require [clojure.string :as str]
            [malli.core :as m]))

(def Event
  "A GuardEvent, judged on data the harness stamped onto it."
  (m/schema [:map {:closed false}]))

(def MatchSpec
  "The `:match/*` map of a GuardRule."
  (m/schema [:map {:closed false}]))

(defn ling-marked?
  "True when `event` carries a ling marker a harness stamped: a positive
   `:ling/depth`, or `:ling/credential?` true. Pure and total."
  [event]
  (let [d (:ling/depth event)]
    (boolean (or (and (integer? d) (pos? d))
                 (true? (:ling/credential? event))))))

(m/=> ling-marked? [:=> [:cat Event] :boolean])

(defn judged-agent?
  "True when `event` comes from an agent that `:match/agent-allow-re` does
   not exempt.

   Contract, in order:
   - no allow pattern, or an unparseable one: false (a malformed rule
     matches nothing);
   - `ling-marked?`: true, whatever `:agent/id` says or whether it is
     present at all (ling markers without an id fail CLOSED);
   - a non-blank `:agent/id`: true unless it full-matches the pattern;
   - otherwise false: no id and no marker is a human or coordinator session.

   Pure and total."
  [event match-spec]
  (let [allow (when-let [p (:match/agent-allow-re match-spec)]
                (try (re-pattern p) (catch Exception _unparseable-allow-re nil)))
        id    (:agent/id event)]
    (boolean (and allow
                  (or (ling-marked? event)
                      (and (string? id)
                           (not (str/blank? id))
                           (not (re-matches allow id))))))))

(m/=> judged-agent? [:=> [:cat Event MatchSpec] :boolean])
