(ns shop.orders)

(defn process-order [order]
  (println "audit" order)
  (persist! order))
