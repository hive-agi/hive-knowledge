(ns hooks.hive-dsl.adt
  "clj-kondo hook for hive-dsl.adt/defadt.

   Transforms (defadt TypeName docstring? & variants) into a `declare` of the
   four vars defadt generates, so downstream references resolve:
     TypeName, <kebab> constructor, <kebab>? predicate, ->​<kebab> coercion."
  (:require [clj-kondo.hooks-api :as api]
            [clojure.string :as str]))

(defn- camel->kebab [s]
  (-> s
      (str/replace #"([a-z0-9])([A-Z])" "$1-$2")
      (str/replace #"([A-Z]+)([A-Z][a-z])" "$1-$2")
      str/lower-case))

(defn defadt
  "Emit `(declare TypeName <ctor> <ctor>? -><ctor>)` for a defadt call."
  [{:keys [node]}]
  (let [type-node (second (:children node))]
    (if (nil? type-node)
      {:node node}
      (let [tname (name (api/sexpr type-node))
            k     (camel->kebab tname)
            names (map (fn [s] (api/token-node (symbol s)))
                       [tname k (str k "?") (str "->" k)])]
        {:node (api/list-node
                (list* (api/token-node 'declare) names))}))))
