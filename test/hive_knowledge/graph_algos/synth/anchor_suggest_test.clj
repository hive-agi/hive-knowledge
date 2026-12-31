(ns hive-knowledge.graph-algos.synth.anchor-suggest-test
  "pick-anchor over its `m/=>` contract: the anchor is a member with maximal
   in-community degree, nil only for an empty community."
  (:require [hive-knowledge.graph-algos.synth.anchor-suggest :as anchor]
            [hive-knowledge.graph-algos.synth.schema :as s]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(defn- degree [id members adj]
  (reduce + 0.0 (keep (fn [[nbr w]] (when (contains? (set members) nbr) w)) (get adj id))))

(hst/deftrifecta-from-schema pick-anchor-law
  hive-knowledge.graph-algos.synth.anchor-suggest/pick-anchor
  {:in        [:cat [:vector {:gen/max 4} s/NodeId]
               [:map-of {:gen/max 4} s/NodeId
                [:map-of {:gen/max 4} s/NodeId [:double {:min 0.0 :max 5.0}]]]]
   :out       [:maybe s/NodeId]
   :rel       (fn [[members adj] out]
                (if (empty? members)
                  (nil? out)
                  (and (some #{out} members)
                       (every? #(<= (degree % members adj) (degree out members adj)) members))))
   :num-tests 200})

(deftest-golden pick-anchor-golden
  "test/golden/graph_algos/synth/pick-anchor.edn"
  {:hub   (anchor/pick-anchor ["a" "b" "c"] {"b" {"a" 1.0 "c" 1.0} "a" {"b" 1.0}})
   :tie   (anchor/pick-anchor ["c" "b"] {})
   :empty (anchor/pick-anchor [] {"a" {"b" 1.0}})
   :outer (anchor/pick-anchor ["a" "b"] {"a" {"z" 9.0} "b" {"a" 1.0}})})
