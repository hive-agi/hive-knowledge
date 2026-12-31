(ns hive-knowledge.enrichment.data-test
  "ADT constructors, predicates, and projections tests."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-knowledge.enrichment.data :as data]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

;; =============================================================================
;; Constructor Tests
;; =============================================================================

;; =============================================================================
;; Facets over the m/=> contracts
;; =============================================================================

(hst/deftrifecta-from-schema resolve-depth-law
  hive-knowledge.enrichment.data/resolve-depth
  {:in        [:cat [:maybe [:enum :shallow :medium :deep "deep" :unknown]]]
   :out       data/DepthPreset
   ;; a known level picks its own preset, anything else falls back to :medium
   :rel       (fn [[d] out]
                (= out (get data/depth-presets (keyword (or d :medium))
                            (:medium data/depth-presets))))
   :num-tests 100})

(hst/deftrifecta-from-schema make-seed-law
  hive-knowledge.enrichment.data/make-seed
  {:in        [:cat data/SeedInput]
   :out       data/Seed
   ;; query is kept; budget is the override or the depth preset's
   :rel       (fn [[in] out]
                (and (data/seed? out)
                     (= (:query in) (:query out))
                     (= (or (:budget in) (:budget (data/resolve-depth (:depth in))))
                        (:budget out))))
   :num-tests 100})

(hst/deftrifecta-from-schema l2-top-nodes-law
  hive-knowledge.enrichment.data/l2-top-nodes
  {:in        [:cat [:map [:subgraph [:map-of :string [:double {:min 0.0 :max 1.0}]]]]
               [:int {:min 0 :max 5}]]
   :out       [:vector :string]
   ;; at most n ids, each in the subgraph, in non-increasing score order
   :rel       (fn [[l2 n] out]
                (let [sg (:subgraph l2)]
                  (and (<= (count out) n)
                       (= (count out) (min n (count sg)))
                       (every? #(contains? sg %) out)
                       (apply >= (cons 1.0 (map sg out))))))
   :num-tests 100})

;; seed? checks the :type tag only (not the other Seed fields), so its domain
;; is a map carrying that tag; corruptions of the tag must be rejected.
(hst/deftrifecta-predicate seed?-law
  hive-knowledge.enrichment.data/seed?
  {:schema [:map [:type [:= :hive-knowledge.enrichment.data/seed]]]})

(deftest-golden projections-golden
  "test/golden/enrichment/data-projections.edn"
  (let [seed (data/make-seed {:query "q" :depth :deep :project-id "p"})
        l1   (data/make-l1-facts {:forms [{:name "a" :complexity {:total 3}}
                                         {:name "b" :complexity {:total 9}}
                                         {:name "c"}]})
        l2   (data/make-l2-relations {:subgraph {"n1" 0.2 "n2" 0.9 "n3" 0.5}})
        l3   (data/make-l3-context {:axioms [:ax] :decisions [:d1 :d2] :conventions [:c]})
        ctx  (data/make-enriched-context {:seed seed :kg-node-ids ["n2"] :ctx-refs {:axioms "ctx-1"}})]
    {:seed          seed
     :file-limit    (data/seed->file-limit seed)
     :form-limit    (data/seed->form-limit {:depth "shallow"})
     :top-forms     (mapv :name (data/l1-top-forms l1 2))
     :top-nodes     (data/l2-top-nodes l2 2)
     :l3-all        (vec (data/l3-all-entries l3))
     :dispatch-refs (data/context->dispatch-refs ctx)
     :predicates    (mapv #(% ctx) [data/seed? data/l1-facts? data/l2-relations?
                                    data/l3-context? data/enriched-context?])}))

(deftest make-seed-test
  (testing "basic seed construction"
    (let [s (data/make-seed {:query "IAddon system"})]
      (is (data/seed? s))
      (is (= "IAddon system" (:query s)))
      (is (= :medium (:depth s)))
      (is (= [] (:paths s)))
      (is (= 5000 (:budget s)))))

  (testing "seed with all options"
    (let [s (data/make-seed {:query "test" :scope "hive-knowledge"
                             :paths ["src/"] :depth :deep :budget 10000})]
      (is (= :deep (:depth s)))
      (is (= ["src/"] (:paths s)))
      (is (= 10000 (:budget s)))
      (is (= "hive-knowledge" (:scope s)))))

  (testing "seed requires non-empty query"
    (is (thrown? AssertionError (data/make-seed {:query ""})))
    (is (thrown? AssertionError (data/make-seed {})))))

(deftest make-l1-facts-test
  (testing "empty L1 facts"
    (let [l1 (data/make-l1-facts {})]
      (is (data/l1-facts? l1))
      (is (= [] (:forms l1)))
      (is (= {} (:ns-graph l1)))
      (is (= [] (:call-sites l1)))
      (is (= 0 (:file-count l1)))))

  (testing "L1 facts with data"
    (let [l1 (data/make-l1-facts {:forms [{:name "foo" :type "defn"}]
                                  :ns-graph {"my.ns" {:requires ["other.ns"]}}
                                  :call-sites [{:caller "a/b" :callee "c/d"}]
                                  :file-count 3})]
      (is (= 1 (count (:forms l1))))
      (is (= 1 (count (:ns-graph l1))))
      (is (= 3 (:file-count l1))))))

(deftest make-l2-relations-test
  (testing "empty L2 relations"
    (let [l2 (data/make-l2-relations {})]
      (is (data/l2-relations? l2))
      (is (= {} (:subgraph l2)))
      (is (= [] (:similar l2)))
      (is (= [] (:clusters l2)))))

  (testing "L2 with subgraph data"
    (let [l2 (data/make-l2-relations
              {:subgraph {"node-1" 0.9 "node-2" 0.5}
               :clusters [{:cluster-id "c1" :nodes [{:id "node-1" :score 0.9}] :size 1}]})]
      (is (= 2 (count (:subgraph l2))))
      (is (= 1 (count (:clusters l2)))))))

(deftest make-l3-context-test
  (testing "empty L3 context"
    (let [l3 (data/make-l3-context {})]
      (is (data/l3-context? l3))
      (is (= [] (:decisions l3)))
      (is (= [] (:axioms l3)))))

  (testing "L3 with entries"
    (let [l3 (data/make-l3-context
              {:decisions [{:id "d1" :content "Use FP" :type "decision"}]
               :axioms [{:id "a1" :content "Axiom" :type "axiom"}]})]
      (is (= 1 (count (:decisions l3))))
      (is (= 1 (count (:axioms l3)))))))

(deftest make-enriched-context-test
  (testing "full enriched context"
    (let [seed (data/make-seed {:query "test"})
          l1   (data/make-l1-facts {})
          l2   (data/make-l2-relations {})
          l3   (data/make-l3-context {})
          ctx  (data/make-enriched-context
                {:seed seed :l1 l1 :l2 l2 :l3 l3
                 :kg-node-ids ["n1" "n2"]
                 :ctx-refs {"enrichment" "ctx-123"}
                 :summary "Test summary"})]
      (is (data/enriched-context? ctx))
      (is (= ["n1" "n2"] (:kg-node-ids ctx)))
      (is (= {"enrichment" "ctx-123"} (:ctx-refs ctx)))
      (is (= "Test summary" (:summary ctx))))))

;; =============================================================================
;; Predicate Tests
;; =============================================================================

(deftest predicate-tests
  (testing "predicates distinguish types"
    (let [seed (data/make-seed {:query "test"})
          l1   (data/make-l1-facts {})
          l2   (data/make-l2-relations {})
          l3   (data/make-l3-context {})]
      (is (data/seed? seed))
      (is (not (data/l1-facts? seed)))
      (is (data/l1-facts? l1))
      (is (not (data/seed? l1)))
      (is (data/l2-relations? l2))
      (is (data/l3-context? l3))
      (is (not (data/seed? {})))
      (is (not (data/seed? nil))))))

;; =============================================================================
;; Projection Tests
;; =============================================================================

(deftest context->dispatch-refs-test
  (testing "extracts dispatch refs"
    (let [ctx (data/make-enriched-context
               {:seed (data/make-seed {:query "test"})
                :l1 (data/make-l1-facts {})
                :l2 (data/make-l2-relations {})
                :l3 (data/make-l3-context {})
                :kg-node-ids ["a" "b"]
                :ctx-refs {"enrichment" "ctx-1"}})]
      (is (= {:ctx-refs {"enrichment" "ctx-1"}
              :kg-node-ids ["a" "b"]}
             (data/context->dispatch-refs ctx))))))

(deftest depth-presets-test
  (testing "resolve-depth returns correct presets"
    (is (= 5 (:file-limit (data/resolve-depth :shallow))))
    (is (= 20 (:file-limit (data/resolve-depth :medium))))
    (is (= 100 (:file-limit (data/resolve-depth :deep))))
    (is (= 20 (:file-limit (data/resolve-depth nil))))))

(deftest l1-top-forms-test
  (testing "returns top N forms by complexity"
    (let [l1 (data/make-l1-facts
              {:forms [{:name "a" :complexity {:total 10}}
                       {:name "b" :complexity {:total 30}}
                       {:name "c" :complexity {:total 20}}]})]
      (is (= ["b" "c"]
             (mapv :name (data/l1-top-forms l1 2)))))))

(deftest l2-top-nodes-test
  (testing "returns top N node IDs by activation"
    (let [l2 (data/make-l2-relations
              {:subgraph {"n1" 0.9 "n2" 0.3 "n3" 0.7}})]
      (is (= ["n1" "n3"]
             (data/l2-top-nodes l2 2))))))

(deftest l3-all-entries-test
  (testing "concatenates in priority order"
    (let [l3 (data/make-l3-context
              {:axioms [{:id "a"}]
               :decisions [{:id "d"}]
               :conventions [{:id "c"}]})]
      (is (= ["a" "d" "c"]
             (mapv :id (data/l3-all-entries l3)))))))
