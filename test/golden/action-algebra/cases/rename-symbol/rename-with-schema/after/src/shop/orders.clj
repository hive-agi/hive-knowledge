(ns shop.orders
  (:require [malli.core :as m]))

(defn canonicalize [s]
  ;; trim whitespace at the seam
  (clojure.string/trim s))

(m/=> canonicalize [:=> [:cat :string] :string])

(defn process-order [order]
  (canonicalize (:id order)))
