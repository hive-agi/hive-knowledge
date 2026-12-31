(ns hooks.clojure-core-logic
  "clj-kondo hooks for clojure.core.logic macros.

   Transforms macro calls into equivalent core forms so kondo
   can analyse bindings, body expressions, and detect errors."
  (:require [clj-kondo.hooks-api :as api]))

(defn run
  "Hook for (run n bindings & goals).
   Drops the count n and analyses bindings + goals as (fn bindings & goals).
   The binding vector stays visible so an unused logic variable is reported."
  [{:keys [node]}]
  (let [[_ _n bindings & goals] (:children node)]
    {:node (api/list-node
            (list* (api/token-node 'fn) bindings goals))}))
