;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.plan
  "`:pred/plan-memory-not-edn`: a memory write of type `plan` whose content
   carries no schema-valid EDN plan.

   The canonical plan is an ```edn block conforming to
   `hive-mcp.plan.schema/Plan` (:id, :title, :steps with :id, :title,
   :depends-on, :priority, :files, :estimate). `plan-to-kanban` falls back to
   markdown headers when no EDN plan is found, which silently drops
   dependencies and priorities, so every card lands in wave 0.

   The host parser is reached through a port, never a require: when hive-mcp's
   parser is loaded it judges the content; otherwise a textual check stands in."
  (:require [clojure.string :as str]
            [hive-guard.core.match :as match]
            [malli.core :as m]))

(def plan-parser
  "The host var that parses and validates plan content."
  'hive-mcp.plan.parser/parse-plan)

(defn textual-edn-plan?
  "Fallback when the host parser is absent: an ```edn block that names :steps."
  [content]
  (boolean (and (string? content)
                (re-find #"(?s)```edn.*:steps.*```" content))))

(m/=> textual-edn-plan? [:=> [:cat :any] :boolean])

(defn host-edn-plan?
  "True when `parse` accepts `content` as an EDN plan."
  [parse content]
  (boolean (try (:success (parse content {:prefer-format :edn}))
                (catch Exception _unparseable false))))

(m/=> host-edn-plan? [:=> [:cat ifn? :any] :boolean])

(def ^:dynamic *edn-plan?*
  "Port: (content) -> boolean, read per call."
  (fn [content]
    (if-let [parse (some-> (find-ns (symbol (namespace plan-parser)))
                           (ns-resolve (symbol (name plan-parser))))]
      (host-edn-plan? parse content)
      (textual-edn-plan? content))))

(defn- field [m k] (or (get m k) (get m (name k))))

(defn- plan-write?
  [m]
  (= "plan" (some-> (field m :type) name str/lower-case)))

(defn plan-contents
  "Contents of every plan-typed write a memory tool input carries: a single
   add/edit, or the operations of a batch-add/batch-edit."
  [input]
  (let [cmd (some-> (field input :command) str)
        ops (if (#{"batch-add" "batch-edit"} cmd)
              (field input :operations)
              (when (#{"add" "edit"} cmd) [input]))]
    (->> ops
         (filter map?)
         (filter plan-write?)
         (map #(field % :content))
         (filter string?))))

(m/=> plan-contents [:=> [:cat :any] [:sequential :string]])

(defn pred-plan-memory-not-edn
  "`:match/pred` implementation over the event's tool input."
  [event _match-spec]
  (boolean (some (complement *edn-plan?*) (plan-contents (:tool/input event)))))

(m/=> pred-plan-memory-not-edn [:=> [:cat :map :any] :boolean])

(defn register-preds!
  "Install `:pred/plan-memory-not-edn` in the guard's predicate registry."
  []
  (match/register-pred! :pred/plan-memory-not-edn #'pred-plan-memory-not-edn))

(m/=> register-preds! [:=> [:cat] :any])
