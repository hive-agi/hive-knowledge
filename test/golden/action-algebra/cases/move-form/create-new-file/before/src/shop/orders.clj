(ns shop.orders)

(defn normalize [s]
  (clojure.string/trim s))

(defn process-order [order]
  (normalize (:id order)))
