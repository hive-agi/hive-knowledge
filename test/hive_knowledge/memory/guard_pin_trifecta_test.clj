(ns hive-knowledge.memory.guard-pin-trifecta-test
  "Trifecta for guard-pin's pure take-pins: markers split off params, ops
   re-keyed by index, params otherwise untouched. Complements the
   deftest-based guard_pin_test (seal prepare chain) with a property facet."
  (:require [clojure.test.check.generators :as gen]
            [hive-knowledge.memory.guard-pin :as guard-pin]
            [hive-test.trifecta :refer [deftrifecta]]))

(def marker-gen
  (gen/one-of
   [(gen/return nil)
    (gen/hash-map :requested (gen/elements [:ephemeral :short :medium :long]))]))

(def op-gen
  (gen/one-of
   [(gen/hash-map :content gen/string-alphanumeric)
    (gen/fmap (fn [[c m]] (cond-> {:content c} m (assoc :guard/duration-pinned m)))
              (gen/tuple gen/string-alphanumeric marker-gen))]))

(def params-gen
  (gen/fmap
   (fn [[top ops]]
     (cond-> {}
       top       (assoc :guard/duration-pinned top)
       (seq ops) (assoc :operations (vec ops))))
   (gen/tuple marker-gen (gen/vector op-gen 0 4))))

(deftrifecta take-pins-splits-markers
  hive-knowledge.memory.guard-pin/take-pins
  {:golden-path "test/golden/memory/take-pins.edn"
   :cases {:empty            {}
           :top-marker       {:guard/duration-pinned {:requested :short}}
           :one-op-marker    {:operations [{:content "a" :guard/duration-pinned {:requested :long}}]}
           :mixed            {:guard/duration-pinned {:requested :medium}
                              :operations [{:content "x"}
                                           {:content "y" :guard/duration-pinned {:requested :short}}]}
           :unrelated-keys   {:content "keep" :tags ["a"]}}
   :gen  params-gen
   :pred (fn [out]
           (and (vector? out) (= 2 (count out))
                (let [[params pins] out]
                  (and (map? params)
                       (vector? pins)
                       (not (contains? params :guard/duration-pinned))
                       (every? map? pins)
                       ;; no op retains the marker
                       (every? (fn [op] (not (and (map? op) (contains? op :guard/duration-pinned))))
                               (:operations params))))))
   :num-tests 150
   :mutations [["keep-markers" (fn [p] [p []])]
               ["drop-pins"    (fn [p] [(dissoc p :guard/duration-pinned) []])]]})
