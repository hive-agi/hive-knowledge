(ns hive-knowledge.graph.graph-read-contracts-test
  "Trifecta facets + contract-coverage gate for the KG read path: edge tiers,
   the bounded edge reader, and the graph.navigate.* tool surface (lookup,
   traverse, shape, paths) that the kg supertool dispatches to.

   Property + mutation facets are synthesized from the m/=> schemas with
   `deftrifecta-from-schema`; each :rel is written from the docstring. The
   navigate handlers are exercised under malli instrumentation against a stub
   edge store and memory, so a contract that drifts from the real shape fails
   here. The last test is the contract-coverage gate over the touched files."
  (:require [clojure.data.json :as json]
            [clojure.set :as set]
            [clojure.test :refer [deftest is testing]]
            [hive-schemas.coverage :as cov]
            [hive-schemas.test :as hst]
            [hive-knowledge.graph.edge-reader :as er]
            [hive-knowledge.graph.edge-tiers :as et]
            [hive-knowledge.graph.navigate.lookup :as lookup]
            [hive-knowledge.graph.navigate.paths :as paths]
            [hive-knowledge.graph.navigate.shape :as shape]
            [hive-knowledge.graph.navigate.traverse :as traverse]
            [hive-knowledge.graph.schemas :as gs]
            [malli.core :as m]
            [malli.instrument :as mi]))

;; =============================================================================
;; Generators' vocabulary
;; =============================================================================

(def ^:private Rel
  [:enum :implements :supersedes :refines :contradicts :applies-to
   :depends-on :derived-from :co-accessed :projects-to :relates :never-registered])

(def ^:private SourceType
  [:maybe [:enum :manual :automated :inferred :co-access :bogus]])

(def ^:private NodeId [:enum "a" "b" "c" "d"])

(def ^:private GenEdge
  [:map
   [:kg-edge/id {:optional true} [:enum "e1" "e2" "e3"]]
   [:kg-edge/from NodeId]
   [:kg-edge/to NodeId]
   [:kg-edge/relation Rel]
   [:kg-edge/confidence {:optional true} [:enum 0.1 0.5 0.9 1.0]]
   [:kg-edge/scope {:optional true} [:enum "p1" "p2"]]
   [:kg-edge/predicate {:optional true} [:enum "causes" "part-of"]]])

(defn- rank [t] (get et/tier-order t))

;; =============================================================================
;; Pure facets — edge tiers
;; =============================================================================

(hst/deftrifecta-from-schema tier-of-is-least-trusted-law
  hive-knowledge.graph.edge-tiers/tier-of
  {:in        [:cat Rel SourceType]
   :out       gs/Tier
   :rel       (fn [[rel st] out]
                (let [by-rel (et/relation-tier rel)
                      by-st  (et/source-type-tier st)]
                  (and (<= (rank out) (rank by-rel))
                       (or (nil? by-st) (<= (rank out) (rank by-st)))
                       (= out (if by-st
                                (min-key rank by-rel by-st)
                                by-rel)))))
   :num-tests 100})

(hst/deftrifecta-from-schema relation-tier-fails-closed-law
  hive-knowledge.graph.edge-tiers/relation-tier
  {:in        Rel
   :out       gs/Tier
   :rel       (fn [rel out]
                (if (contains? (et/relation-tiers) rel)
                  (= out (get (et/relation-tiers) rel))
                  (= out et/default-tier)))
   :num-tests 100})

(hst/deftrifecta-from-schema expansion-edge-default-gate-law
  hive-knowledge.graph.edge-tiers/expansion-edge?
  {:in        [:map [:relation Rel] [:source-type SourceType]]
   :out       :boolean
   :rel       (fn [edge out]
                (= out (contains? et/default-expansion-tiers (et/edge-tier edge))))
   :num-tests 100})

;; =============================================================================
;; Pure facets — lookup + traverse projections
;; =============================================================================

(defn- neighbor-of [[edge current]] (lookup/edge->neighbor edge current))

(hst/deftrifecta-from-schema edge->neighbor-law
  hive-knowledge.graph.graph-read-contracts-test/neighbor-of
  {:in        [:tuple GenEdge NodeId]
   :out       [:maybe :string]
   :rel       (fn [[edge current] out]
                (= out (if (= current (:kg-edge/from edge))
                         (:kg-edge/to edge)
                         (:kg-edge/from edge))))
   :num-tests 100})

(defn- node-view-of [[edge current]] (lookup/edge->node-view edge current))

(hst/deftrifecta-from-schema edge->node-view-law
  hive-knowledge.graph.graph-read-contracts-test/node-view-of
  {:in        [:tuple GenEdge NodeId]
   :out       gs/NodeView
   :rel       (fn [[edge current] out]
                (and (= (:node-id out) (lookup/edge->neighbor edge current))
                     (= (:confidence out) (:kg-edge/confidence edge))
                     (= (:scope out) (:kg-edge/scope edge))
                     (= (:predicate out) (:kg-edge/predicate edge))
                     (= (contains? out :predicate)
                        (some? (:kg-edge/predicate edge)))))
   :num-tests 100})

(defn- filtered [[edges opts]] (vec (lookup/filter-edges edges opts)))

(hst/deftrifecta-from-schema filter-edges-is-a-gate-law
  hive-knowledge.graph.graph-read-contracts-test/filtered
  {:in        [:tuple [:vector GenEdge]
               [:map
                [:min-confidence {:optional true} [:enum 0.0 0.5 0.95]]
                [:exclude-relations {:optional true} [:set Rel]]
                [:relations {:optional true} [:set Rel]]]]
   :out       [:vector GenEdge]
   :rel       (fn [[edges {:keys [min-confidence exclude-relations relations]}] out]
                (and (set/subset? (set out) (set edges))
                     (every? (fn [e]
                               (and (or (nil? min-confidence)
                                        (>= (or (:kg-edge/confidence e) 1.0) min-confidence))
                                    (not (contains? exclude-relations (:kg-edge/relation e)))
                                    (or (nil? relations)
                                        (contains? relations (:kg-edge/relation e)))))
                             out)))
   :num-tests 100})

(defn- view-of [[edge current route]] (traverse/neighbor-view edge current route 1))

(hst/deftrifecta-from-schema neighbor-view-route-shape-law
  hive-knowledge.graph.graph-read-contracts-test/view-of
  {:in        [:tuple GenEdge NodeId gs/Route]
   :out       :map
   :rel       (fn [[edge current route] out]
                (and (= (:relation out) (:kg-edge/relation edge))
                     (= (:node-id out) (lookup/edge->neighbor edge current))
                     (not (contains? out :scope))
                     (= (contains? out :depth) (contains? #{:outline :focus} route))
                     (= (contains? out :from) (= :focus route))))
   :num-tests 100})

(def ^:private fixed-adjacent
  "Adjacent-edges port: node a carries e1 with a predicate."
  (fn [node _dir]
    (when (= "a" node)
      [{:kg-edge/id "e1" :kg-edge/from "a" :kg-edge/to "b"
        :kg-edge/relation :relates :kg-edge/predicate "causes"}])))

(defn- hop-views [[ids edges]] (paths/path-edge-views ids edges fixed-adjacent))

(hst/deftrifecta-from-schema path-edge-views-law
  hive-knowledge.graph.graph-read-contracts-test/hop-views
  {:in        [:tuple [:vector {:min 1 :max 3} NodeId]
               [:vector {:min 1 :max 3} [:map [:kg-edge/id [:enum "e1" "e9"]]]]]
   :out       [:vector :map]
   :rel       (fn [[ids edges] out]
                (and (= (count out) (min (count ids) (count edges)))
                     (every? true?
                             (map (fn [from edge view]
                                    (if (and (= "a" from) (= "e1" (:kg-edge/id edge)))
                                      (and (= "causes" (:predicate view)) (= "b" (:node-id view)))
                                      (= edge view)))
                                  ids edges out))))
   :num-tests 100})

;; =============================================================================
;; Effectful surface — under malli instrumentation, stubbed host
;; =============================================================================

(def ^:private graph-nses
  '[hive-knowledge.graph.edge-tiers hive-knowledge.graph.edge-reader
    hive-knowledge.graph.navigate.lookup hive-knowledge.graph.navigate.traverse
    hive-knowledge.graph.navigate.shape hive-knowledge.graph.navigate.paths])

(defmacro ^:private instrumented
  "Run body with every graph read contract instrumented; collect violations."
  [& body]
  `(let [viol# (atom [])
         data# (select-keys (m/function-schemas) graph-nses)]
     (mi/instrument! {:data data# :report (fn [t# d#] (swap! viol# conj [t# (:fn-name d#)]))})
     (try ~@body
          @viol#
          (finally (mi/unstrument! {:data data#})))))

(def ^:private stub-edges
  [{:kg-edge/id "e1" :kg-edge/from "a" :kg-edge/to "b" :kg-edge/relation :implements
    :kg-edge/confidence 0.9 :kg-edge/scope "p1"}
   {:kg-edge/id "e2" :kg-edge/from "b" :kg-edge/to "c" :kg-edge/relation :relates
    :kg-edge/confidence 0.8 :kg-edge/scope "p1" :kg-edge/predicate "causes"}
   {:kg-edge/id "e3" :kg-edge/from "a" :kg-edge/to "d" :kg-edge/relation :co-accessed
    :kg-edge/confidence 0.4 :kg-edge/scope "p2"}])

(defn- from* [id] (filterv #(= id (:kg-edge/from %)) stub-edges))
(defn- to* [id] (filterv #(= id (:kg-edge/to %)) stub-edges))

(def ^:private stub-reader
  (reify er/IEdgeReader
    (-scoped [_ scope] (filterv #(= scope (:kg-edge/scope %)) stub-edges))
    (-limited [_ limit] (vec (take limit stub-edges)))
    (-from [_ ids] (into {} (map (juxt identity from*)) ids))
    (-to [_ ids] (into {} (map (juxt identity to*)) ids))))

(defn- entry [id]
  (when (#{"a" "b" "c" "d"} id)
    {:id id :type "note" :tags ["t1" "t2"] :content (str "line one of " id "\n\nline two")}))

(defn- stub-search [_query & _opts] [{:id "a" :distance 0.1} {:id "b" :distance 0.3}])

(defn- stub-path-handler [{:keys [from_node to_node]}]
  {:type "text"
   :text (json/write-str (if (= from_node to_node)
                           {:path-exists false}
                           {:path-exists true :path ["a" "b"] :length 1
                            :edges [{:kg-edge/id "e1" :kg-edge/relation "implements"}]}))})

(defn- body [res] (lookup/from-json (:text res)))

(deftest graph-read-contracts-hold-on-the-real-paths
  (let [real-resolve lookup/try-resolve
        viol
        (instrumented
         (with-redefs [lookup/get-edges-from from*
                       lookup/get-edges-to   to*
                       lookup/get-entry      entry
                       lookup/try-resolve    (fn [sym]
                                               (if (= sym 'hive-mcp.vectordb.facade/search-similar)
                                                 stub-search
                                                 (real-resolve sym)))
                       lookup/resolve-kg-handler (fn [n] (when (= n "handle-kg-find-path")
                                                           stub-path-handler))]
           (binding [er/*edge-reader* stub-reader]
             (testing "edge tiers"
               (is (= :curated (et/tier-of :implements)))
               (is (= :derived (et/tier-of :implements :automated)))
               (is (= :statistical (et/edge-tier {:kg-edge/relation :co-accessed})))
               (is (contains? (et/statistical-relations) :projects-to))
               (is (= :derived (et/register-relation-tier! :graph-read-test/rel :derived)))
               (is (= :derived (et/relation-tier "graph-read-test/rel")))
               (is (false? (et/expansion-edge? {:relation :co-accessed} nil))))
             (testing "edge reader"
               (is (= 2 (count (er/read-edges {:scope "p1"}))))
               (is (= 3 (count (er/read-edges {:scope ["p1" "p2"]}))))
               (is (= 1 (count (er/read-edges {:limit 1}))))
               (is (thrown? clojure.lang.ExceptionInfo (er/read-edges {})))
               (is (= 3 (count (er/scoped-or-capped nil))))
               (is (= 1 (count (er/scoped-or-capped "p2" 10))))
               (is (= 3 (count (er/neighborhood-edges ["a"]))))
               (is (= 2 (count (er/neighborhood-edges #{"a"} {:hops 1}))))
               (is (= 1 (count (er/neighborhood-edges ["b"] {:hops 1 :scope "p1" :max-edges 1})))))
             (testing "lookup"
               (is (= 2 (count (lookup/adjacent-edges "a" :outgoing))))
               (is (= 2 (count (lookup/adjacent-edges "b" :both))))
               (is (= "line one of a\nline two" (:preview (lookup/node-preview "a"))))
               (is (nil? (lookup/node-preview "zzz")))
               (is (= {:error "x"} (body (lookup/error-result "x"))))
               (is (= "Core KG handler not available"
                      (:error (body (lookup/proxy-to-core {:command "stats"})))))
               (is (nil? (lookup/from-json 42))))
             (testing "traverse"
               (is (= ["b"] (map :node-id (:results (body (traverse/handle-outline {:start_node "a"})))))
                   "outline gates the statistical tier (:co-accessed, :relates) by default")
               (is (= ["b"] (map :node-id (:results (body (traverse/handle-focus
                                                             {:start_node "a" :max_depth 3})))))
                   "focus: co-accessed below 0.5 and :relates (statistical) are gated out")
               (is (= 2 (:total-edges (body (traverse/handle-expand {:node_id "a" :direction :outgoing})))))
               (is (= 0 (:new-count (body (traverse/handle-frontier {:around "b" :seen ["a"]}))))
                   "frontier: :relates is statistical, gated by default")
               (is (= 1 (:new-count (body (traverse/handle-frontier {:around "b" :seen ["a"]
                                                                   :relations ["relates"]}))))
                   "an explicit allow-list wins outright")
               (is (= 2 (:count (body (traverse/handle-summarize {:ids ["a" "zzz"]})))))
               (is (contains? (body (traverse/handle-outline {:start_node ""})) :error)))
             (testing "shape"
               (is (= 2 (:result-count (body (shape/handle-explore {:query "alpha"})))))
               (is (= "a" (get-in (body (shape/handle-neighborhood {:node_id "a"})) [:node :id])))
               (is (contains? (body (shape/handle-neighborhood {:node_id "zzz"})) :error))
               (is (= 2 (count (:by-relation (body (shape/handle-orient {:scope "p1"}))))))
               (is (= 3 (:total-edges (body (shape/handle-orient {}))))))
             (testing "paths"
               (let [rel (body (paths/handle-relate {:from_node "a" :to_node "b"}))]
                 (is (true? (:path-exists rel)))
                 (is (= ["a" "b"] (map :id (:path rel)))))
               (is (false? (:path-exists (body (paths/handle-relate {:from_node "a" :to_node "a"})))))
               (is (contains? (body (paths/handle-relate {:from_node "" :to_node "b"})) :error))
               (let [deep (body (paths/handle-deep-explore {:query "alpha"}))]
                 (is (= "a" (get-in deep [:seed :id])))
                 (is (vector? (:neighborhood deep))))))))]
    (is (empty? viol) (str "contract violations: " (pr-str viol)))))

;; =============================================================================
;; Contract coverage gate
;; =============================================================================

(cov/deftest-contract-coverage graph-read-path-is-contracted
  {:paths  ["src/hive_knowledge/graph/edge_tiers.clj"
            "src/hive_knowledge/graph/edge_reader.clj"
            "src/hive_knowledge/graph/schemas.clj"
            "src/hive_knowledge/graph/navigate.clj"
            "src/hive_knowledge/graph/navigate"]
   :exempt {}})
