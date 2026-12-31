(ns shop.boundary)

(defn charge-io [amount]
  (send-payment! amount))
