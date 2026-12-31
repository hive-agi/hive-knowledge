(ns shop.orders)

(defn process-order [order]
  (normalize (:id order)))
