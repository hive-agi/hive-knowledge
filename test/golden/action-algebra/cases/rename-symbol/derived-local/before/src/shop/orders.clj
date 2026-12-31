(ns shop.orders)

(defn normalize [s]
  ;; trim whitespace at the seam
  (clojure.string/trim s))

(defn process-order [order]
  (normalize (:id order)))
