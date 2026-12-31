(ns hive-knowledge.activation.spread-contract-test
  "Schema-driven facets for `activation.spread`: the relation filter, the
   explanation of a ring entry, and the bounded walk through a stub
   IEdgeSource (the port, never the KG)."
  (:require [clojure.test :refer [use-fixtures]]
            [hive-knowledge.activation.spread :as spread]
            [hive-knowledge.graph.edge-tiers :as et]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(def ^:private RelationFilterIn
  [:cat
   [:map [:relations {:optional true} [:vector [:enum "refines" :implements :co-accessed]]]]
   [:map [:min-confidence [:enum 0.0 0.5]]]])

(hst/deftrifecta-from-schema relation-filter-law
  hive-knowledge.activation.spread/relation-filter
  {:in          RelationFilterIn
   :out         spread/FilterOpts
   ;; named relations win; otherwise the statistical tier is excluded
   :rel         (fn [[goal bounds] out]
                  (and (= (:min-confidence out) (:min-confidence bounds))
                       (if (seq (:relations goal))
                         (= (:relations out) (set (map keyword (:relations goal))))
                         (= (:exclude-relations out) (et/statistical-relations)))))
   :golden-path "test/golden/activation/spread-relation-filter.edn"
   :num-tests   150})

(def ^:private StrongestIn
  ;; node "x" with edges to a seed, a scored node and an unscored node
  [:cat
   [:map-of [:enum "x"]
    [:vector [:map [:target [:enum "s" "y" "z"]]
              [:weight [:enum 0.2 0.8 1.0]]
              [:relation [:enum :refines :implements :depends-on]]]]]
   [:map-of [:enum "y" "z"] [:enum 0.3 0.9]]
   [:set [:enum "s"]]
   [:enum "x" "absent"]])

(hst/deftrifecta-from-schema strongest-relation-law
  hive-knowledge.activation.spread/strongest-relation
  {:in          StrongestIn
   ;; the contract says :any (a relation is whatever the edge carries); this
   ;; generator only emits keyword relations, so the test can say more
   :out         [:maybe :keyword]
   ;; the relation of an edge whose act*weight is maximal; nil when no edge
   ;; reaches a seed or a scored node
   :rel         (fn [[adj scores seeds node] out]
                  (let [cands (keep (fn [{:keys [target weight relation]}]
                                      (when-let [a (cond (seeds target) 1.0
                                                         (contains? scores target) (double (scores target)))]
                                        [(* a (double weight)) relation]))
                                    (get adj node))]
                    (if (empty? cands)
                      (nil? out)
                      (let [best (apply max (map first cands))]
                        (some #(and (= best (first %)) (= out (second %))) cands)))))
   :golden-path "test/golden/activation/spread-strongest-relation.edn"
   :num-tests   300})

;; --- the walk through the PORT --------------------------------------------

(defn- edge [from to rel]
  {:kg-edge/from from :kg-edge/to to :kg-edge/relation rel :kg-edge/confidence 1.0})

(defrecord MapEdgeSource [m]
  spread/IEdgeSource
  (-incident [_ node-id] (get m node-id [])))

(def ^:private graph
  {"a" [(edge "a" "b" :refines) (edge "a" "c" :implements) (edge "a" "n" :co-accessed)]
   "b" [(edge "b" "d" :depends-on)]})

(use-fixtures :each
  (fn [t] (binding [spread/*edge-source* (->MapEdgeSource graph)] (t))))

(defn- rounded [m] (into (sorted-map) (map (fn [[k v]] [k (/ (Math/round (* 1000.0 v)) 1000.0)])) m))

(deftest-golden spread-walk-golden
  "test/golden/activation/spread-walk.edn"
  {:incident      (mapv :kg-edge/to (spread/incident-edges "a" (spread/relation-filter {} spread/default-bounds) 60))
   :capped        (count (spread/incident-edges "a" {:min-confidence 0.0} 1))
   :hood-depth-1  (mapv :kg-edge/to (spread/neighbourhood ["a"] (assoc spread/default-bounds :depth 1)
                                                          (spread/relation-filter {} spread/default-bounds)))
   :hood-depth-2  (mapv :kg-edge/to (spread/neighbourhood ["a"] (assoc spread/default-bounds :depth 2)
                                                          (spread/relation-filter {} spread/default-bounds)))
   :walk-scores   (rounded (:scores (spread/walk ["a"] {:bounds {:depth 2}})))
   :walk-none     (spread/walk [] {})
   :isolated      (spread/walk ["zz"] {})
   :ring          (mapv (juxt :id :via) (spread/ring ["a"] {:bounds {:depth 2}} 9))
   :spread-from   (spread/spread-from ["a"] {:bounds {:depth 2}} 3)
   :spread-none   (spread/spread-from [] {} 3)})
