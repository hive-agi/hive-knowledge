(ns hive-knowledge.enrichment.pipeline-test
  "Pure pipeline tests — data-in/data-out, no mocks needed."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-knowledge.enrichment.data :as data]
            [hive-knowledge.enrichment.pipeline :as pipeline]
            [hive-cppb.core :as cppb]
            [hive-dsl.result :as r]
            [clojure.string]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

;; =============================================================================
;; Test Fixtures
;; =============================================================================

(def test-seed
  (data/make-seed {:query "IAddon system" :depth :medium}))

(def test-l1
  (data/make-l1-facts
   {:forms [{:name "init!" :type "defn" :ns "my.init" :complexity {:total 15}}
            {:name "init!" :type "defn" :ns "my.init" :complexity {:total 15}} ; duplicate
            {:name "handle-code" :type "defn" :ns "my.tools" :complexity {:total 8}}
            {:name "helper" :type "defn" :ns "my.tools" :complexity {:total 3}}]
    :ns-graph {"my.init" {:requires ["my.tools"]}
               "my.tools" {:requires ["clojure.string"]}}
    :call-sites [{:caller "my.init/init!" :callee "my.tools/handle-code"}]
    :file-count 2}))

(def test-l2
  (data/make-l2-relations
   {:subgraph {"node-1" 0.9 "node-2" 0.7 "node-3" 0.3}
    :similar [{:node-id "node-4" :score 0.6}]
    :clusters [{:cluster-id "c1" :nodes [{:id "node-1" :score 0.9}
                                         {:id "node-2" :score 0.7}]
                :size 2}]}))

(def test-l3
  (data/make-l3-context
   {:decisions [{:id "d1" :content "Use functional composition" :type "decision"
                 :tags ["fp"] :score 0.8}
                {:id "d2" :content "Prefer data over objects" :type "decision"
                 :tags ["data"] :score 0.4}]
    :conventions [{:id "c1" :content "Use rescue macro for IO" :type "convention"
                   :tags ["error-handling"] :score 0.6}]
    :axioms [{:id "a1" :content "Deterministic first" :type "axiom"
              :tags ["core"] :score 0.9}]}))

;; =============================================================================
;; Facets over the m/=> contracts
;; =============================================================================

(def ^:private GenEntry
  "Generated L3 entries: ids drawn from a small pool so duplicates occur."
  [:map [:id [:enum "e1" "e2" "e3" "e4"]] [:content [:string {:max 30}]]
   [:score [:double {:min 0.0 :max 1.0}]]])

(def ^:private GenL3
  [:map [:axioms [:vector {:max 6} GenEntry]] [:decisions [:vector {:max 6} GenEntry]]
   [:conventions [:vector {:max 6} GenEntry]]])

(def ^:private GenL1
  [:map [:forms [:vector {:max 6} [:map [:name [:enum "a" "b" "c"]] [:ns [:enum "x" "y"]]]]]])

(def ^:private GenL2
  [:map [:subgraph [:map-of [:enum "e1" "e2" "n1" "n2"] [:double {:min 0.0 :max 1.0}]]]])

(defn- distinct-by? [f coll] (apply distinct? (cons ::sentinel (map f coll))))

(hst/deftrifecta-from-schema merge-and-deduplicate-law
  hive-knowledge.enrichment.pipeline/merge-and-deduplicate
  {:in        [:cat GenL1 GenL2 GenL3]
   :out       pipeline/Merged
   ;; forms unique by [name ns], every L3 category unique by :id, nothing invented
   :rel       (fn [[l1 _ l3] out]
                (and (distinct-by? (juxt :name :ns) (get-in out [:l1 :forms]))
                     (= (set (map (juxt :name :ns) (:forms l1)))
                        (set (map (juxt :name :ns) (get-in out [:l1 :forms]))))
                     (every? (fn [k] (and (distinct-by? :id (get-in out [:l3 k]))
                                          (= (set (map :id (k l3)))
                                             (set (map :id (get-in out [:l3 k]))))))
                             [:axioms :decisions :conventions])))
   :num-tests 100})

(hst/deftrifecta-from-schema enforce-budget-law
  hive-knowledge.enrichment.pipeline/enforce-budget
  {:in        [:cat [:map [:l1 :map] [:l2 :map] [:l3 GenL3]] [:maybe [:int {:min 0 :max 400}]]]
   :out       pipeline/Merged
   ;; caps per category (5 axioms, 10 others) and never more than the input
   :rel       (fn [[merged _] out]
                (let [l3 (:l3 out)]
                  (and (<= (count (:axioms l3)) (min 5 (count (get-in merged [:l3 :axioms]))))
                       (<= (count (:decisions l3)) (min 10 (count (get-in merged [:l3 :decisions]))))
                       (<= (count (:conventions l3)) (min 10 (count (get-in merged [:l3 :conventions])))))))
   :num-tests 100})

(hst/deftrifecta-from-schema extract-dispatch-refs-law
  hive-knowledge.enrichment.pipeline/extract-dispatch-refs
  {:in        [:cat [:map [:l1 :map] [:l2 GenL2] [:l3 GenL3]]]
   :out       pipeline/MergedWithRefs
   ;; distinct ids, at most 15, each from the subgraph or the L3 entries
   :rel       (fn [[merged] out]
                (let [ids (:kg-node-ids out)
                      pool (into (set (keys (get-in merged [:l2 :subgraph])))
                                 (map :id (data/l3-all-entries (:l3 merged))))]
                  (and (distinct-by? identity ids) (<= (count ids) 15)
                       (every? pool ids))))
   :num-tests 100})

(deftest-golden run-pipeline-golden
  "test/golden/enrichment/pipeline-run.edn"
  (let [ctx  (pipeline/run-pipeline test-seed test-l1 test-l2 test-l3)
        long (apply str (repeat 300 "x"))
        tiny (pipeline/enforce-budget
              {:l1 {} :l2 {}
               :l3 {:axioms [] :conventions []
                    :decisions [{:id "big" :content long} {:id "next" :content "y"}]}}
              400)]
    {:kg-node-ids     (:kg-node-ids ctx)
     :forms           (mapv :name (get-in ctx [:l1 :forms]))
     :decisions       (mapv (juxt :id :score) (get-in ctx [:l3 :decisions]))
     :summary         (:summary ctx)
     ;; an entry larger than what is left is truncated to fit and ends the category
     :tiny-budget     (mapv (juxt :id (comp count :content)) (get-in tiny [:l3 :decisions]))
     :result-ok?      (r/ok? (pipeline/run-pipeline-result test-seed test-l1 test-l2 test-l3))}))

;; =============================================================================
;; Step Tests
;; =============================================================================

(deftest merge-and-deduplicate-test
  (testing "deduplicates L1 forms by [name ns]"
    (let [result (pipeline/merge-and-deduplicate test-l1 test-l2 test-l3)]
      ;; Original has 4 forms but 2 are duplicates of init!
      (is (= 3 (count (get-in result [:l1 :forms]))))))

  (testing "preserves L2 and L3 structure"
    (let [result (pipeline/merge-and-deduplicate test-l1 test-l2 test-l3)]
      (is (= (:subgraph test-l2) (get-in result [:l2 :subgraph])))
      (is (= 1 (count (get-in result [:l3 :axioms])))))))

(deftest rank-by-relevance-test
  (testing "boosts entries present in subgraph"
    (let [;; Create L3 with an entry whose ID matches a subgraph node
          l3-with-match (data/make-l3-context
                         {:decisions [{:id "node-1" :content "Matching" :score 0.5}
                                      {:id "other" :content "Not matching" :score 0.5}]})
          merged (pipeline/merge-and-deduplicate test-l1 test-l2 l3-with-match)
          ranked (pipeline/rank-by-relevance merged test-seed)
          decisions (get-in ranked [:l3 :decisions])]
      ;; node-1 should be boosted (in subgraph), other should not
      (is (> (:score (first decisions))
             (:score (second decisions)))))))

(deftest enforce-budget-test
  (testing "trims entries to fit budget"
    (let [;; Create large L3 content that exceeds a small budget
          big-l3 (data/make-l3-context
                  {:axioms (mapv (fn [i] {:id (str "a" i)
                                          :content (apply str (repeat 500 "x"))
                                          :type "axiom"})
                                 (range 10))
                   :decisions (mapv (fn [i] {:id (str "d" i)
                                             :content (apply str (repeat 500 "x"))
                                             :type "decision"})
                                    (range 10))})
          merged (pipeline/merge-and-deduplicate test-l1 test-l2 big-l3)
          result (pipeline/enforce-budget merged 1000)]
      ;; Should have fewer entries than original
      (is (< (+ (count (get-in result [:l3 :axioms]))
                (count (get-in result [:l3 :decisions])))
             20))))

  (testing "preserves all entries when within budget"
    (let [merged (pipeline/merge-and-deduplicate test-l1 test-l2 test-l3)
          result (pipeline/enforce-budget merged 50000)]
      (is (= (count (:axioms test-l3))
             (count (get-in result [:l3 :axioms])))))))

(deftest extract-dispatch-refs-test
  (testing "extracts top node IDs from subgraph + L3"
    (let [merged (pipeline/merge-and-deduplicate test-l1 test-l2 test-l3)
          result (pipeline/extract-dispatch-refs merged)]
      (is (vector? (:kg-node-ids result)))
      (is (pos? (count (:kg-node-ids result))))
      ;; Should include top subgraph nodes
      (is (some #(= "node-1" %) (:kg-node-ids result))))))

(deftest synthesize-summary-test
  (testing "generates non-empty summary"
    (let [merged (pipeline/merge-and-deduplicate test-l1 test-l2 test-l3)
          with-refs (pipeline/extract-dispatch-refs merged)
          result (pipeline/synthesize-summary with-refs test-seed)]
      (is (string? (:summary result)))
      (is (pos? (count (:summary result))))
      (is (clojure.string/includes? (:summary result) "IAddon system")))))

;; =============================================================================
;; Full Pipeline Test
;; =============================================================================

(deftest run-pipeline-test
  (testing "full pipeline produces EnrichedContext"
    (let [result (pipeline/run-pipeline test-seed test-l1 test-l2 test-l3)]
      (is (data/enriched-context? result))
      (is (= test-seed (:seed result)))
      (is (data/l1-facts? (:l1 result)))
      (is (data/l2-relations? (:l2 result)))
      (is (data/l3-context? (:l3 result)))
      (is (vector? (:kg-node-ids result)))
      (is (string? (:summary result)))))

  (testing "pipeline with empty data"
    (let [empty-l1 (data/make-l1-facts {})
          empty-l2 (data/make-l2-relations {})
          empty-l3 (data/make-l3-context {})
          result (pipeline/run-pipeline test-seed empty-l1 empty-l2 empty-l3)]
      (is (data/enriched-context? result))
      (is (= [] (:kg-node-ids result))))))

;; =============================================================================
;; M3: CPPB-shaped Pipeline (Result threading)
;; =============================================================================

(deftest run-pipeline-cppb-test
  (testing "CPPB pipeline returns Result wrapping EnrichedContext"
    (let [bundle {:seed test-seed :l1 test-l1 :l2 test-l2 :l3 test-l3}
          res    (pipeline/run-pipeline-cppb bundle)]
      (is (r/ok? res))
      (is (data/enriched-context? (:ok res)))
      (is (= test-seed (:seed (:ok res))))))

  (testing "run-pipeline-result is a thin Result wrapper over the legacy 4-arg call"
    (let [legacy (pipeline/run-pipeline test-seed test-l1 test-l2 test-l3)
          res    (pipeline/run-pipeline-result test-seed test-l1 test-l2 test-l3)]
      (is (r/ok? res))
      (is (= (:summary legacy) (:summary (:ok res))))
      (is (= (:kg-node-ids legacy) (:kg-node-ids (:ok res))))
      (is (= (:l1 legacy) (:l1 (:ok res))))
      (is (= (:l3 legacy) (:l3 (:ok res))))))

  (testing "CPPB metadata is set on the pipeline var"
    (is (cppb/pipeline? #'pipeline/run-pipeline-cppb))
    (is (= :pipeline (:cppb/role (meta #'pipeline/run-pipeline-cppb)))))

  (testing "promoter wrappers carry :cppb/role :promoter"
    (is (cppb/promoter? #'pipeline/merge-and-deduplicate-p))
    (is (cppb/promoter? #'pipeline/assemble-p))))
