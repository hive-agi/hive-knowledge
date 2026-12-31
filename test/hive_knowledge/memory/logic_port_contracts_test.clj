(ns hive-knowledge.memory.logic-port-contracts-test
  "Trifecta for the logic-search port: search-adt, kgmem, relations and
   logic-search.

   Property + mutation facets are synthesized from the m/=> schemas with
   `deftrifecta-from-schema`; each :rel is written from the docstring. The
   relation goals are exercised against an InMemKGMem fixture. The last test is
   the contract-coverage gate over the four files."
  (:require [clojure.core.logic :as l]
            [clojure.test :refer [deftest is testing]]
            [hive-schemas.coverage :as cov]
            [hive-schemas.test :as hst]
            [hive-knowledge.memory.kgmem :as kgmem]
            [hive-knowledge.memory.logic-search :as ls]
            [hive-knowledge.memory.relations :as rel]
            [hive-knowledge.memory.search-adt :as sa]
            [malli.core :as m]))

;; =============================================================================
;; search-adt
;; =============================================================================

(def ^:private Row [:map [:id :string] [:score :int]])

(hst/deftrifecta-from-schema from-vanilla-law
  hive-knowledge.memory.search-adt/from-vanilla
  {:in        Row
   :out       [:and sa/Hit [:map [:adt/variant [:= :hit/vector]] [:id :string] [:payload Row]]]
   :rel       (fn [r out] (and (= (:id r) (:id out)) (= r (:payload out))))
   :num-tests 100})

(hst/deftrifecta-from-schema from-tag-law
  hive-knowledge.memory.search-adt/from-tag
  {:in        [:cat Row [:vector :string]]
   :out       [:and sa/Hit [:map [:adt/variant [:= :hit/tag]] [:id :string]
                            [:payload [:map [:matched-tags [:vector :string]]]]]]
   :rel       (fn [[r tags] out]
                (and (= (:id r) (:id out))
                     (= (assoc r :matched-tags tags) (:payload out))))
   :num-tests 100})

(hst/deftrifecta-from-schema from-kg-law
  hive-knowledge.memory.search-adt/from-kg
  {:in        [:cat Row :string]
   :out       [:and sa/Hit [:map [:adt/variant [:= :hit/kg]] [:id :string]
                            [:payload [:map [:kg-seed :string]]]]]
   :rel       (fn [[r seed] out] (= (assoc r :kg-seed seed) (:payload out)))
   :num-tests 100})

(hst/deftrifecta-from-schema cluster-of-law
  hive-knowledge.memory.search-adt/cluster-of
  {:in        [:cat Row [:vector Row]]
   :out       [:and sa/Hit [:map [:adt/variant [:= :hit/cluster]]
                            [:members [:vector :any]]]]
   :rel       (fn [[rep members] out]
                (and (= rep (:representative out))
                     (= (vec members) (:members out))
                     (= (:id rep) (:id out))))
   :num-tests 100})

(defn- lifted
  "A lifted hit of each leaf variant, plus a cluster over it."
  [variant row]
  (let [leaf (case variant
               :vector (sa/from-vanilla row)
               :tag    (sa/from-tag row ["t"])
               :kg     (sa/from-kg row "seed"))]
    leaf))

(def ^:private HitIn [:cat [:enum :vector :tag :kg] :boolean Row])

(defn- hit-of [[variant cluster? row]]
  (let [leaf (lifted variant row)]
    (if cluster? (sa/cluster-of leaf [leaf leaf]) leaf)))

(defn- payload-of-built [variant cluster? row] (sa/payload (hit-of [variant cluster? row])))
(defn- hit-id-of-built [variant cluster? row] (sa/hit-id (hit-of [variant cluster? row])))
(defn- result-of-built [variant cluster? row] (sa/to-result-map (hit-of [variant cluster? row])))

(hst/deftrifecta-from-schema payload-law
  hive-knowledge.memory.logic-port-contracts-test/payload-of-built
  {:in        HitIn
   :out       [:map [:id :string]]
   :rel       (fn [[_ _ row] out] (= (:id row) (:id out)))
   :num-tests 100})

(hst/deftrifecta-from-schema hit-id-law
  hive-knowledge.memory.logic-port-contracts-test/hit-id-of-built
  {:in        HitIn
   :out       :string
   :rel       (fn [[_ _ row] out] (= (:id row) out))
   :num-tests 100})

(hst/deftrifecta-from-schema to-result-map-law
  hive-knowledge.memory.logic-port-contracts-test/result-of-built
  {:in        HitIn
   :out       [:map [:id :string] [:source [:enum "vanilla" "tag" "kg"]]]
   :rel       (fn [[variant cluster? row] out]
                (and (= (:source out) ({:vector "vanilla" :tag "tag" :kg "kg"} variant))
                     (= (:score row) (:score out))
                     (= (when cluster? 2) (:cluster-size out))))
   :num-tests 100})

(deftest search-adt-nil-tolerance
  (testing "an unknown variant lowers to nil instead of throwing"
    (is (nil? (sa/payload {})))
    (is (nil? (sa/hit-id {})))
    (is (nil? (sa/to-result-map {:adt/variant :zz})))))

;; =============================================================================
;; kgmem
;; =============================================================================

(def ^:private Facts
  [:map
   [:tags [:map-of [:enum "a" "b" "c"] [:set [:enum "x" "y"]]]]
   [:edges [:vector [:map [:from [:enum "a" "b" "c"]] [:to [:enum "a" "b" "c"]]
                     [:relation [:enum :refines :implements :co-accessed]]]]]])

(hst/deftrifecta-from-schema in-mem-law
  hive-knowledge.memory.kgmem/->in-mem
  {:in        Facts
   :out       kgmem/KGMem
   :rel       (fn [{:keys [tags edges]} store]
                (and (every? (fn [[id ts]] (= ts (kgmem/mem-tags-of store id))) tags)
                     (= (count edges)
                        (reduce + 0 (map #(count (kgmem/mem-edges-from store % nil))
                                         ["a" "b" "c"])))
                     (= #{} (kgmem/mem-tags-of store "unknown"))))
   :num-tests 100})

(deftest default-registry-round-trips
  (let [store (kgmem/->in-mem {})]
    (binding [kgmem/*kgmem* nil]
      (is (nil? (kgmem/get-default))))
    (with-redefs [kgmem/*kgmem* nil]
      (is (identical? store (kgmem/set-default! store)))
      (is (identical? store (kgmem/get-default))))
    (is (thrown? AssertionError (kgmem/set-default! {})))
    (is (m/validate kgmem/KGMem store))
    (is (not (m/validate kgmem/KGMem {})))))

;; =============================================================================
;; relations — every relation is a goal; its answers come from the store
;; =============================================================================

(def ^:private store
  (kgmem/->in-mem
   {:tags  {"hub" #{"arch"} "c1" #{"fp" "arch"} "c2" #{"fp"} "old" #{"fp"}}
    :edges [{:from "c1" :to "hub" :relation :refines}
            {:from "c2" :to "hub" :relation :applies-to}
            {:from "c1" :to "c2" :relation :implements}
            {:from "c2" :to "old" :relation :supersedes}]
    :meta  {"hub" {:type :convention :scope :global}
            "c1"  {:type :principle :scope :global}
            "c2"  {:type :decision :scope :proj}
            "old" {:type :decision :scope :proj}}}))

(def ^:private window ["hub" "c1" "c2" "old"])

(deftest relations-are-goals-answered-by-the-store
  (is (= #{1 2 3} (set (l/run* [q] (rel/in-coll q [1 2 3])))))
  (is (empty? (l/run* [q] (rel/in-coll q []))))
  (is (= #{"fp" "arch"} (set (l/run* [t] (rel/tag-of store "c1" t)))))
  (is (empty? (l/run* [q] (rel/tag-of store q "fp"))) "fresh id with no universe fails")
  (is (= #{"c1" "c2" "old"} (set (l/run* [q] (rel/tag-of store q "fp" window)))))
  (is (= #{["hub" :refines] ["c2" :implements]}
         (set (l/run* [to r] (rel/kg-edge store "c1" to r)))))
  (is (= [:principle] (l/run* [t] (rel/type-of store "c1" t))))
  (is (= [:proj] (l/run* [s] (rel/scope-of store "c2" s))))
  (is (= ["c1"] (l/run* [q] (rel/refines* store "hub" q))))
  (is (= ["c2"] (l/run* [q] (rel/applies-to* store "hub" q))))
  (is (= ["c1"] (l/run* [q] (rel/implements* store "c2" q))))
  (is (= #{"hub" "c1"} (set (l/run* [q] (rel/in-coll q window) (rel/tag-any store ["arch"] window q)))))
  (is (seq (l/run 1 [q] (rel/superseded* store "old"))))
  (is (empty? (l/run 1 [q] (rel/superseded* store "c2"))))
  (is (empty? (l/run 1 [q] (rel/not-superseded* store "old"))))
  (is (seq (l/run 1 [q] (rel/not-superseded* store "c2"))))
  (is (empty? (l/run 1 [q] (rel/not-suppressed* store "old"))))
  (is (seq (l/run 1 [q] (rel/not-suppressed* store "c1" {:strict-contradictions? true}))))
  (testing "every relation's result satisfies the Goal contract"
    (is (every? fn? [(rel/in-coll 1 []) (rel/tag-of store 1 2) (rel/kg-edge store 1 2 3)
                     (rel/type-of store 1 2) (rel/scope-of store 1 2)
                     (rel/tag-any store [] [] 1) (rel/superseded* store 1)
                     (rel/not-superseded* store 1) (rel/not-suppressed* store 1)]))))

;; =============================================================================
;; logic-search
;; =============================================================================

(hst/deftrifecta-from-schema spec-from-query-law
  hive-knowledge.memory.logic-search/spec-from-query
  {:in        [:maybe [:enum "Stratified Design" "the DDD way" "" "a" "fp-style refactor"]]
   :out       [:map [:tags {:optional true} [:vector {:min 1 :max 15} :string]]]
   :rel       (fn [q out]
                (if (contains? out :tags)
                  (every? #(= % (clojure.string/lower-case %)) (:tags out))
                  (or (nil? q) (< (count q) 3))))
   :num-tests 50})

(def ^:private SpecIn
  [:map
   [:tags {:optional true} [:vector {:max 2} [:enum "fp" "arch"]]]
   [:type {:optional true} [:enum :principle :decision :convention]]
   [:hub {:optional true} [:= "hub"]]
   [:include-superseded? {:optional true} :boolean]])

(defn- search-fixture
  "logic-search over the fixture store, seeded at the hub, two hops."
  [spec]
  (ls/search spec {:kgmem store :seed-ids ["hub"] :depth 2}))

(hst/deftrifecta-from-schema search-law
  hive-knowledge.memory.logic-port-contracts-test/search-fixture
  {:in        SpecIn
   :out       ls/SearchResult
   :rel       (fn [spec out]
                (let [ids (:ok out)
                      w   (set (kgmem/mem-window store ["hub"] 2))]
                  (and (vector? ids)
                       (every? w ids)
                       (= (count ids) (count (distinct ids)))
                       (or (:include-superseded? spec) (not (some #{"old"} ids)))
                       (or (nil? (:type spec))
                           (every? #(= (:type spec) (:type (kgmem/mem-meta store %))) ids)))))
   :num-tests 100})

(deftest search-railway-edges
  (binding [kgmem/*kgmem* nil]
    (is (= :logic-search/no-kgmem (:error (ls/search {} {:seed-ids ["a"]})))))
  (is (= {:ok []} (ls/search {} {:kgmem store :seed-ids []})))
  (is (fn? (ls/search-goal store {} window (l/lvar))))
  (is (m/validate ls/SearchResult (ls/search {} {:kgmem store :seed-ids ["hub"]}))))

;; =============================================================================
;; Contract coverage gate
;; =============================================================================

(cov/deftest-contract-coverage logic-port-is-contracted
  {:paths  ["src/hive_knowledge/memory/search_adt.clj"
            "src/hive_knowledge/memory/kgmem.clj"
            "src/hive_knowledge/memory/relations.clj"
            "src/hive_knowledge/memory/logic_search.clj"]
   :exempt {}})
