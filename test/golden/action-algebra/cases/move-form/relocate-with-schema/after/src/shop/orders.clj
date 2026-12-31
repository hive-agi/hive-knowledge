(ns shop.orders
  (:require [malli.core :as m]))

(defn process-order [order]
  (normalize (:id order)))
