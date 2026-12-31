(ns shop.orders)

(defn process-order [order]
  (persist! order))
