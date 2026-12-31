(ns shop.util
  (:require [malli.core :as m]))

(defn tag [x] x)

(defn normalize [s]
  (clojure.string/trim s))

(m/=> normalize [:=> [:cat :string] :string])
