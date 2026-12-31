(ns hive-knowledge.enrichment.promoters.graph-trifecta-test
  "Trifecta facet for the L1->L2 graph promoter. Name-matched via `.<x>-test`;
   complements the deftests in graph-test. promote-to-l2 is pure given its
   args (kg-edges, semantic-seeds, opts); no ports."
  (:require [clojure.string]
            [clojure.test :refer [deftest is testing]]
            [hive-schemas.test :as hst]
            [hive-knowledge.enrichment.data :as data]
            [hive-knowledge.enrichment.promoters.graph :as graph]))

(def ^:private NsGraphIn
  [:map-of :string [:map [:requires {:optional true} [:vector :string]]
                         [:imports {:optional true} [:vector :string]]]])

(def ^:private KgEdgeIn
  [:vector {:max 6}
   [:map [:from :string] [:to :string]
         [:relation [:enum :depends-on :refines :implements]]
         [:confidence [:double {:min 0.0 :max 1.0}]]]])

(def ^:private SeedsIn
  [:map-of {:max 6} :string [:double {:min 0.0 :max 1.0}]])

;; The law: empty semantic-seeds -> empty subgraph; otherwise subgraph keys are
;; drawn from the union of edge endpoints and seed ids, scores in [0,1], and
;; max-nodes caps the subgraph size.
(hst/deftrifecta-from-schema promote-to-l2-law
  hive-knowledge.enrichment.promoters.graph/promote-to-l2
  {:in          [:cat
                 [:map [:ns-graph {:optional true} NsGraphIn]
                       [:call-sites {:optional true} [:vector [:map [:caller :string] [:callee :string]]]]]
                 KgEdgeIn
                 SeedsIn]
   :out         data/L2Relations
   ;; Empty seeds -> empty subgraph. Otherwise subgraph keys are drawn from the
   ;; union of seed ids, kg-edge endpoints, ns-graph names + required nses
   ;; (ns-graph->edges), and the ns prefixes of call-site caller/callee
   ;; strings (call-sites->edges splits on "/"); scores are in [0,1].
   :rel         (fn [[l1 kg-edges seeds] out]
                  (and (data/l2-relations? out)
                       (if (empty? seeds)
                         (empty? (:subgraph out))
                         (let [cs-ns (fn [s] (first (clojure.string/split (str s) #"/")))
                               nsg   (:ns-graph l1)
                               nodes (into (set (keys seeds))
                                           (concat (mapcat (juxt :from :to) kg-edges)
                                                   (map str (keys nsg))
                                                   (mapcat (fn [{:keys [requires]}] (map str requires)) (vals nsg))
                                                   (mapcat (fn [{:keys [caller callee]}]
                                                             [(cs-ns caller) (cs-ns callee)])
                                                           (:call-sites l1))))]
                           (and (every? #(contains? nodes %) (keys (:subgraph out)))
                                (every? #(<= 0.0 % 1.0) (vals (:subgraph out))))))))
   :golden-path "test/golden/enrichment/promote-to-l2.edn"
   :num-tests   100})

(deftest promote-to-l2-max-nodes-law-test
  (testing "max-nodes option caps the subgraph"
    (let [l1 (data/make-l1-facts {:ns-graph {"a" {:requires ["b" "c" "d"]}}})
          l2 (graph/promote-to-l2 l1 [] {"a" 1.0} {:max-nodes 2})]
      (is (<= (count (:subgraph l2)) 2)))))

(deftest promote-to-l2-nil-inputs-test
  (testing "nil kg-edges and nil seeds are accepted (permissive in)"
    (let [l2 (graph/promote-to-l2 (data/make-l1-facts {:ns-graph {"a" {:requires ["b"]}}}) nil nil)]
      (is (data/l2-relations? l2))
      (is (empty? (:subgraph l2))))))
