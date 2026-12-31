(ns shop.orders
  (:require [malli.core :as m]))

(defn normalize [s]
  (clojure.string/trim s))

(m/=> normalize [:=> [:cat :string] :string])

(defn process-order [order]
  (normalize (:id order)))
