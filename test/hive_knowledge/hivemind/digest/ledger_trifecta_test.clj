;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.hivemind.digest.ledger-trifecta-test
  "Trifectas for the pure ILedger transitions: properties over the contract
   schemas (the ledger input is always an empty ledger, so each case starts
   from the same lawful state), relations written from the ns docstring."
  (:require [clojure.string :as str]
            [hive-schemas.test :as hst]
            [hive-knowledge.hivemind.digest.ledger :as ledger]))

;; The contract's Ledger?/Waiter? carry :gen/gen constant generators, so the
;; properties start from an empty ledger (a lawful state every transition is
;; total over).

(hst/deftrifecta-from-schema admit-trifecta
  ledger/admit
  {:in  [:cat ledger/Ledger? :any ledger/Waiter? number?]
   :out [:tuple ledger/Ledger? [:enum :inflight :full :new]]
   :rel (fn [[_ledger key waiter _now] [l' outcome]]
          (and (= :new outcome)
               (= 1 (ledger/pending-count l'))
               ;; admitting the same key again joins the waiters
               (= :inflight (second (ledger/admit l' key waiter 0)))))
   :num-tests 50})

(hst/deftrifecta-from-schema settle-trifecta
  ledger/settle
  {:in  [:cat ledger/Ledger? :any :any :any number?]
   :out ledger/Ledger?
   :rel (fn [_ l']
          (zero? (ledger/pending-count l')))
   :num-tests 50})

(hst/deftrifecta-from-schema abandon-trifecta
  ledger/abandon
  {:in  [:cat ledger/Ledger? :any]
   :out ledger/Ledger?
   :rel (fn [_ l']
          (zero? (ledger/pending-count l')))
   :num-tests 50})

(hst/deftrifecta-from-schema take-for-trifecta
  ledger/take-for
  {:in  [:cat ledger/Ledger? :any int? int? number?]
   :out [:tuple ledger/Ledger? [:maybe [:sequential ledger/WireEntry]]]
   :rel (fn [[_ledger caller _n _max-chars _now] [_l' entries]]
          (if (and caller (not (and (string? caller) (str/blank? caller))))
            (nil? entries)
            true))
   :num-tests 50})
