(ns shop.orders)

(defn charge [amount]
  (send-payment! amount)
  :ok)
