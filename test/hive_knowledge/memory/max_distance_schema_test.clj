(ns hive-knowledge.memory.max-distance-schema-test
  "The `max_distance` relevance-floor arg works in the smart-search
   interceptor; this pins that the memory tool schema ADVERTISES it, so an
   agent can discover and pass it."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.init :as init]))

(defn- memory-ext []
  (get @#'init/schema-extensions "memory"))

(deftest memory-schema-advertises-max-distance
  (let [prop (get (memory-ext) "max_distance")]
    (testing "typed as a number so MCP clients send 0.45, not \"0.45\""
      (is (= "number" (:type prop))))
    (testing "described as a search-only floor on lower-is-closer distance"
      (is (str/includes? (:description prop) "[search]"))
      (is (str/includes? (:description prop) "lower = closer")))))

(deftest max-distance-does-not-shadow-existing-memory-extensions
  (is (every? #(contains? (memory-ext) %)
              ["include_kg" "include_superseded" "logic_search" "max_distance"])))
