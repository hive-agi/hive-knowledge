;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.working-memory.holder
  "Who works a kanban card, for the workspace's scope gate.

   The memory read scope rule looks only at the caller's PROJECT. A ling whose
   cwd lies in another project than its card, or one woken from a park under
   another project, was refused its own card's workspace. This namespace adds
   the second ground: the caller works the card. It reuses the host's own
   rules (kanban claim, wake lineage), resolved softly; with no host nobody
   works a card and the scope rule stands alone."
  (:require [clojure.string :as str]
            [hive-addon.host :as host]
            [malli.core :as m]))

(host/defsoft kanban-entry
  'hive-mcp.vectordb.kanban-facade/get-entry-by-id
  :absent (constantly nil))

(host/defsoft entry-content
  'hive-mcp.tools.kanban.transitions/entry-content
  :absent (constantly nil))

(host/defsoft claim-of
  'hive-mcp.tools.kanban.claim/claim-of
  :absent (constantly nil))

(host/defsoft owner-key
  'hive-mcp.tools.kanban.claim/owner-key
  :absent (fn [id] id))

(host/defsoft same-lineage?
  'hive-mcp.tools.kanban.claim/same-lineage?
  :absent (constantly false))

(host/defsoft same-ling?
  'hive-mcp.await.lineage/same-ling?
  :absent (fn [owner current] (= owner current)))

(defn live-ports
  "The host's rules as the ports `works-card?` reads."
  []
  {:claim-owner   (fn [card-id] (:owner (claim-of (entry-content (kanban-entry card-id)))))
   :owner-key     (fn [id] (owner-key id))
   :same-ling?    (fn [owner current] (same-ling? owner current))
   :same-lineage? (fn [caller holder card-id] (same-lineage? caller holder card-id))})

(defn works-card?
  "True when CALLER works card CARD-ID: it holds the card's claim, it is the
   holder woken from a park, or the host counts it as working the card for the
   holder (spawned for the card, or by the holder). False for a blank caller
   or card, and when a port throws."
  [{:keys [claim-owner owner-key same-ling? same-lineage?]} caller card-id]
  (boolean
   (when-not (or (str/blank? (some-> caller str)) (str/blank? (some-> card-id str)))
     (try
       (let [holder (claim-owner card-id)]
         (or (and holder (= (owner-key holder) (owner-key caller)))
             (and holder (same-ling? holder caller))
             ;; The host compares the holder with the ling's parent, and two
             ;; nils are equal there. With no claim the caller stands in for
             ;; the holder, so only "spawned for this card" can hold.
             (same-lineage? caller (or holder caller) card-id)))
       (catch Exception _ false)))))

(m/=> live-ports [:=> [:cat] [:map-of :keyword ifn?]])
(m/=> works-card? [:=> [:cat [:map-of :keyword ifn?] :any :any] :boolean])
