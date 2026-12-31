;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.activation.resolver
  "Goal -> eligible memory ids. One multimethod, one method per resolution
   strategy.

   A rule's `:then :goal` says WHICH memories it wants; how that question gets
   answered is a separate, OPEN question. Today a tag/type window narrowed by
   core.logic; next a spread over the knowledge graph; later an embedding
   neighbourhood. A `defmethod` adds one, and the engine never learns its name.

   Dispatch is `(:kind goal)`, defaulting to `:logic`, so every goal written
   before this namespace existed resolves byte for byte as it did.

   Total by construction: every method answers with a vector of ids. Activation
   runs on EVERY tool call, so a resolver that throws must cost the pins and
   nothing else."
  (:require [hive-dsl.result :as r]
            [hive-knowledge.memory.logic-search :as logic]
            [hive-spi.memory.ports :as ports]
            [hive-spi.memory.registry :as mp]
            [taoensso.timbre :as log]
            [malli.core :as m]
            [hive-knowledge.memory.read-answer :as read-answer]))

(def seed-limit
  "Ids pulled by tag/type to anchor a resolution window."
  40)

(defn goal-kind
  "Resolution strategy `goal` asks for. `:logic` when the goal does not say."
  [goal]
  (or (:kind goal) :logic))

(defn seed-ids
  "Ids anchoring a resolution window for `goal`: a plain tag/type query against
   the store, capped at `seed-limit`. Returns [] with no store or on any
   failure, including a store that answers a failed read (an error map)."
  [goal]
  (try
    (if-not (mp/store-set?)
      []
      (let [store (mp/get-store)
            q (cond-> {:limit seed-limit}
                (seq (:tags goal)) (assoc :tags (vec (:tags goal)))
                (:type goal) (assoc :type (name (:type goal))))]
        (into [] (keep :id) (read-answer/entries :activation/seed-ids
                                                 (ports/query-entries store q)))))
    (catch Throwable t
      (log/debug t "activation: seed query failed")
      [])))

(defmulti resolve-ids
  "Eligible ids for `goal`, at most `limit`, strongest first. Dispatches on
   `goal-kind`."
  (fn [goal _limit] (goal-kind goal)))

(defmethod resolve-ids :default
  [goal _limit]
  (log/warn "activation: no resolver registered for goal kind"
            (goal-kind goal) "- no ids from this rule")
  [])

(defmethod resolve-ids :logic
  [goal limit]
  (let [seeds (seed-ids goal)]
    (if (empty? seeds)
      []
      (let [res (try
                  (logic/search goal {:seed-ids seeds :limit limit})
                  (catch Throwable t
                    (log/debug t "activation: logic-search threw")
                    nil))]
        (vec (take limit (if (r/ok? res) (:ok res) seeds)))))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Goal
  "A rule's `:then :goal`: tags/type to seed from, :kind to resolve with.
   Open, because each resolver method reads its own keys."
  [:maybe
   [:map
    [:kind {:optional true} :keyword]
    [:tags {:optional true} [:maybe [:sequential :string]]]
    [:type {:optional true} [:maybe [:or :keyword :string]]]]])

(m/=> goal-kind [:=> [:cat Goal] :keyword])
(m/=> seed-ids [:=> [:cat Goal] [:vector :any]])
