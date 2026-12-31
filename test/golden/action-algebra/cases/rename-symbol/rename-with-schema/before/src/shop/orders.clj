(ns shop.orders
  (:require [malli.core :as m]))

(defn normalize [s]
  ;; trim whitespace at the seam
  (clojure.string/trim s))

(m/=> normalize [:=> [:cat :string] :string])

(defn process-order [order]
  (normalize (:id order)))
