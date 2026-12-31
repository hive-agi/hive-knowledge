(ns shop.inventory
  "Stock levels for the storefront.")

(defn lookup-key
  "Normalize a SKU into a lookup key."
  [sku]
  ;; case-insensitive: warehouse scanners shout
  (clojure.string/lower-case sku))

(defn in-stock? [db sku]
  (pos? (get db (lookup-key sku) 0)))

(defn reserve [db sku]
  (when (in-stock? db sku)
    (update db (lookup-key sku) dec)))
