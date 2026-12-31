;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.consent-stub
  "A stub operator for guard tests, injected through the existing consent seam
   (`:ask :consent` or an asker argument), never by redefining a var.

   A real consent channel answers a yes with `guard.consent/Evidence`: which
   channel and surface asked, who answered, when, and the request answered.
   `asker` builds a stub that does the same: its fn answers as before
   (`(r/ok :granted)` for the operator's yes, an err for anything else), and a
   yes is reported with evidence for the very request it was handed, as if a
   person at surface :stub-dialog had clicked Allow."
  (:require [hive-dsl.result :as r]
            [hive-knowledge.host.cloak :as cloak]))

(def approver "operator@stub-dialog")

(defn evidence
  "The evidence a stub surface reports for a yes to `request` on channel `ch`."
  ([request] (evidence :test request))
  ([ch request]
   {:consent/channel        ch
    :consent/surface        :stub-dialog
    :consent/approver       approver
    :consent/answer         :allow
    :consent/human-surface? true
    :consent/asked-at       1
    :consent/answered-at    2
    :consent/request        request}))

(defn yes?
  "True for the answer a stub fn gives for the operator's yes."
  [answer]
  (and (map? answer) (= :granted (:ok answer))))

(defn asker
  "A stub consent channel `ch` over `f` ((fn [request] answer)): a yes from
   `f` comes back with evidence for that request; anything else unchanged."
  [ch f]
  (cloak/local-asker ch (fn [request]
                          (let [answer (f request)
                                t      (System/currentTimeMillis)]
                            (if (yes? answer)
                              (r/ok (assoc (evidence ch request)
                                           :consent/asked-at t :consent/answered-at t))
                              answer)))))
