(ns hive-knowledge.crystal.util
  (:require [hive-dsl.result :refer [rescue]]
            [hive-addon.host :as host]
            [malli.core :as m]))

(declare try-resolve-sym)

(m/=> try-resolve-sym [:=> [:cat :any] [:maybe [:fn var?]]])

(defn try-resolve-sym "Resolve a fully-qualified symbol, or nil when it cannot be resolved.
   Alias of hive-addon.host/resolve-var, which is the fleet's single copy." [& args] (apply host/resolve-var args))
