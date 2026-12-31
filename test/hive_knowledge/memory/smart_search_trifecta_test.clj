(ns hive-knowledge.memory.smart-search-trifecta-test
  "Tests for the smart-search enrichment pipeline on rows in the shape
   production answers: only :id :type :tags :distance :title. The order of the
   rows and what counts as a duplicate: search-ranking-test.

   These tests exercise the pure pipeline only — no Datahike, no KG,
   no embedding round-trips. The enrichment futures are covered by
   integration tests under test/hive_knowledge/integration/."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-dsl.adt :as adt]
            [hive-dsl.result :as r]
            [hive-knowledge.memory.smart-search :as ss]
            [hive-knowledge.memory.search-adt :as hit]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-knowledge.memory.kgmem]
            [hive-knowledge.memory.search-ranking]))

;; =============================================================================
;; Generators — production shape (only :id :type :tags :distance :title)
;; =============================================================================

(defn- prod-result
  "Build a search result in the shape `format-search-result` produces:
   only :id :type :tags :distance :title. No :preview/:document/:content.
   This is the shape that broke the original dedup."
  [id title]
  {:id id :type "principle" :tags [] :distance 0.5 :title title})

(def gen-distinct-titles
  (gen/let [n      (gen/choose 2 10)
            titles (gen/vector-distinct
                     (gen/not-empty gen/string-alphanumeric)
                     {:num-elements n})
            ids    (gen/vector-distinct (gen/fmap str gen/uuid) n)]
    (mapv prod-result ids titles)))

;; =============================================================================
;; Golden facet — production-shape dedup must NOT collapse distinct hits
;; =============================================================================

(deftrifecta dedup-prod-shape-preserves-distinct
  hive-knowledge.memory.search-ranking/distinct-entries
  {:cases {[(prod-result "a" "Stratified Design layered architecture")
            (prod-result "b" "CPPB collect promote pipeline boundary")
            (prod-result "c" "Onion architecture concentric layers")
            (prod-result "d" "Domain-driven design bounded contexts")
            (prod-result "e" "Railway-oriented programming Result")]
           5

           ;; Empty input
           [] 0

           ;; Single result
           [(prod-result "x" "Solo entry")] 1}
   :xf    count
   :gen   gen-distinct-titles
   :pred  vector?
   :num-tests 100})

;; =============================================================================
;; ADT facet — SearchHit closed-set + lift/lower round-trip
;; =============================================================================

(def gen-vanilla-payload
  (gen/let [id    (gen/fmap str gen/uuid)
            title (gen/not-empty gen/string-alphanumeric)]
    (prod-result id title)))

(deftest searchhit-variants-closed
  (testing "Only the four declared variants are valid"
    (is (= #{:hit/vector :hit/tag :hit/kg :hit/cluster}
           (adt/type-variants :SearchHit)))))

(defspec hit-vector-roundtrip 100
  (prop/for-all [r gen-vanilla-payload]
    (let [h     (hit/from-vanilla r)
          back  (hit/to-result-map h)]
      (and (adt/adt-valid? h)
           (= :hit/vector (:adt/variant h))
           (= (:id r) (hit/hit-id h))
           (= "vanilla" (:source back))))))

(deftest cluster-payload-recurses-to-representative
  (testing "to-result-map on :hit/cluster lowers via the representative"
    (let [r1   (prod-result "a" "Alpha")
          r2   (prod-result "b" "Bravo")
          h1   (hit/from-vanilla r1)
          h2   (hit/from-vanilla r2)
          clst (hit/cluster-of h1 [h1 h2])
          back (hit/to-result-map clst)]
      (is (= "vanilla" (:source back)))
      (is (= "a"       (:id back)))
      (is (= 2         (:cluster-size back))))))

;; =============================================================================
;; Railway facet — pipeline never throws; falls back on synthetic err
;; =============================================================================

(deftest enrich-search-graceful-on-empty
  (testing "Empty vanilla → empty enriched (no enrichment to do)"
    (is (= [] (get-in (ss/enrich {:query "anything" :rows [] :limit 15}) [:ok :rows])))))

;; =============================================================================
;; W3 — logic-search stage integration via IKGMem fixture
;; =============================================================================

(def logic-fixture
  (hive-knowledge.memory.kgmem/->in-mem
    {:tags  {"hub-strat"  #{"stratified-design" "architecture"}
             "child-cppb" #{"cppb" "fp" "stratified-design"}
             "logic-only" #{"stratified-design" "fp"}}
     :edges [{:from "child-cppb" :to "hub-strat" :relation :refines}
             {:from "logic-only" :to "hub-strat" :relation :refines}]
     :meta  {"hub-strat"  {:type :convention :scope :global :created 100}
             "child-cppb" {:type :principle  :scope :global :created 110}
             "logic-only" {:type :principle  :scope :global :created 120}}}))

(deftest stage-logic-rerank-splices-discovered-ids
  (testing "Logic stage discovers ids via :refines and splices into tag-hits-map"
    (let [stage-fn @#'hive-knowledge.memory.smart-search/stage-logic-rerank
          state {:query "stratified-design fp"
                 :vanilla-results [{:id "hub-strat"  :title "Stratified"}
                                    {:id "child-cppb" :title "CPPB"}]
                 :tag-hits-map {}
                 :max-results 15}]
      (binding [hive-knowledge.memory.kgmem/*kgmem* logic-fixture]
        (with-redefs [hive-knowledge.memory.smart-search/logic-search-enabled?
                      (constantly true)]
          (let [out (stage-fn state)]
            (is (hive-dsl.result/ok? out))
            (is (contains? (-> out :ok :tag-hits-map) "logic-only")
                "logic-only refines hub-strat and matches the tag — must surface")
            (is (= #{"logic"} (get-in (:ok out) [:tag-hits-map "logic-only"]))
                "Splice marks the source as 'logic' for provenance tracing")))))))

(deftest stage-logic-rerank-passthrough-when-flag-off
  (testing "Explicit flag-off pass-through — operators can disable per-process"
    (let [stage-fn @#'hive-knowledge.memory.smart-search/stage-logic-rerank
          state {:query "anything"
                 :vanilla-results [{:id "x"}]
                 :tag-hits-map {"existing" #{"tag-A"}}
                 :max-results 15}]
      (binding [hive-knowledge.memory.kgmem/*kgmem* logic-fixture]
        (with-redefs [hive-knowledge.memory.smart-search/logic-search-enabled?
                      (constantly false)]
          (let [out (stage-fn state)]
            (is (hive-dsl.result/ok? out))
            (is (= state (:ok out))
                "Stage must be a strict no-op when feature flag is explicitly off")))))))

(deftest stage-logic-rerank-passthrough-when-no-kgmem
  (testing "Missing IKGMem default → pass-through, never err (graceful)"
    (let [stage-fn @#'hive-knowledge.memory.smart-search/stage-logic-rerank
          state {:query "anything"
                 :vanilla-results [{:id "x"}]
                 :tag-hits-map {}
                 :max-results 15}]
      (binding [hive-knowledge.memory.kgmem/*kgmem* nil]
        (with-redefs [hive-knowledge.memory.smart-search/logic-search-enabled?
                      (constantly true)]
          (let [out (stage-fn state)]
            (is (hive-dsl.result/ok? out))
            (is (= state (:ok out))
                "No kgmem must NEVER demote results or err — pass through")))))))

(deftest enrich-search-passthrough-on-prod-shape
  (testing "Distinct vanilla titles survive enrichment, in their order"
    (let [vanilla [(prod-result "a" "Stratified design")
                   (prod-result "b" "CPPB pipeline")
                   (prod-result "c" "Onion architecture")
                   (prod-result "d" "DDD bounded context")
                   (prod-result "e" "Railway-oriented")]
          enriched (get-in (ss/enrich {:query "design" :rows vanilla :limit 15}) [:ok :rows])]
      (is (= (mapv :id vanilla)
             (filterv (set (map :id vanilla)) (map :id enriched)))))))
