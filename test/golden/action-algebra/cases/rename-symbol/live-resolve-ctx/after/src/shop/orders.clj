(ns shop.orders)

(defn canonicalize [s]
  ;; trim whitespace at the seam
  (clojure.string/trim s))

(defn process-order [order]
  (canonicalize (:id order)))
