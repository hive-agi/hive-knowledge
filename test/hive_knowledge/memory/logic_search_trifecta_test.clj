(ns hive-knowledge.memory.logic-search-trifecta-test
  "Trifecta tests for logic-search over IKGMem.

   Design goals proven here:
   - DIP — logic-search depends only on the IKGMem abstraction, never
     on Datahike/Datalevin. We instantiate an InMemKGMem fixture and
     run real (run*) queries against it.
   - ISP — IKGMem exposes 5 methods; the test fixture implements them
     all from a tiny fact map (no DB infra needed).
   - Railway — `search` returns hive-dsl.result; tests assert ok? on
     the happy paths and err? on the missing-store edge case."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.core.logic :as l]
            [hive-dsl.result :as r]
            [hive-knowledge.memory.kgmem :as kgmem]
            [hive-knowledge.memory.relations :as rel]
            [hive-knowledge.memory.logic-search :as ls]
            [clojure.string]))

;; =============================================================================
;; Fixture — Stratified Design hub + 4 children, mirrors the live KG shape
;; =============================================================================

(def fixture-facts
  {:tags  {"hub-strat"   #{"stratified-design" "architecture"}
           "child-cppb"  #{"cppb" "fp" "stratified-design"}
           "child-slap"  #{"slap" "abstraction" "refactoring"}
           "child-onion" #{"onion" "architecture" "ddd"}
           "child-acd"   #{"acd" "fp" "actions-calculations-data"}
           "unrelated"   #{"random" "noise"}}
   :edges [{:from "child-cppb"  :to "hub-strat" :relation :refines}
           {:from "child-slap"  :to "hub-strat" :relation :refines}
           {:from "child-onion" :to "hub-strat" :relation :derived-from}
           {:from "child-acd"   :to "hub-strat" :relation :refines}]
   :meta  {"hub-strat"   {:type :convention :scope :global  :created 100}
           "child-cppb"  {:type :principle  :scope :global  :created 110}
           "child-slap"  {:type :convention :scope :global  :created 120}
           "child-onion" {:type :decision   :scope :hive-mcp :created 130}
           "child-acd"   {:type :principle  :scope :global  :created 140}
           "unrelated"   {:type :note       :scope :other    :created 150}}})

(def fixture-store (kgmem/->in-mem fixture-facts))

(def all-ids
  (vec (concat (keys (:tags fixture-facts))
               ["dangling"])))

;; =============================================================================
;; Golden — relation primitives
;; =============================================================================

(deftest tag-of-id-ground
  (testing "Given a ground id, tag-of enumerates its tags"
    (let [tags (l/run* [t] (rel/tag-of fixture-store "child-cppb" t))]
      (is (= #{"cppb" "fp" "stratified-design"} (set tags))))))

(deftest tag-of-unknown-id-empty
  (testing "Unknown id has no tags (empty result, no exception)"
    (is (empty? (l/run* [t] (rel/tag-of fixture-store "ghost" t))))))

(deftest kg-edge-from-ground-enumerates-outgoing
  (testing "from ground → all outgoing edges"
    (let [pairs (l/run* [to rel] (rel/kg-edge fixture-store "child-cppb" to rel))]
      (is (= [["hub-strat" :refines]] pairs)))))

(deftest kg-edge-to-ground-enumerates-incoming
  (testing "to ground → all incoming edges"
    (let [from-ids (l/run* [f] (l/fresh [rel]
                                  (rel/kg-edge fixture-store f "hub-strat" rel)))]
      (is (= #{"child-cppb" "child-slap" "child-onion" "child-acd"}
             (set from-ids))))))

(deftest refines-star-finds-children
  (testing "refines* hub q enumerates ids that :refines hub"
    (let [children (l/run* [q] (rel/refines* fixture-store "hub-strat" q))]
      (is (= #{"child-cppb" "child-slap" "child-acd"}
             (set children))
          "child-onion uses :derived-from, not :refines, so excluded"))))

(deftest type-of-ground-ok
  (testing "type-of with id ground filters by :type"
    (is (= [:principle]
           (l/run* [t] (rel/type-of fixture-store "child-cppb" t))))))

;; =============================================================================
;; Golden — search composer
;; =============================================================================

(deftest search-by-hub
  (testing "search with :hub returns its refining children"
    (let [res (ls/search {:hub "hub-strat"}
                         {:kgmem    fixture-store
                          :seed-ids ["hub-strat"]
                          :depth    1})]
      (is (r/ok? res))
      (is (= #{"child-cppb" "child-slap" "child-acd"}
             (set (:ok res)))))))

(deftest search-by-tags-and-type
  (testing "search with :tags + :type filters intersection"
    (let [res (ls/search {:tags ["fp"]
                          :type :principle}
                         {:kgmem    fixture-store
                          :seed-ids ["hub-strat"]
                          :depth    1})]
      (is (r/ok? res))
      ;; child-cppb (fp + principle) and child-acd (fp + principle) both qualify.
      (is (= #{"child-cppb" "child-acd"} (set (:ok res)))))))

(deftest search-empty-seeds-returns-empty-ok
  (testing "Empty seeds yield ok with empty ids — not an error"
    (let [res (ls/search {:hub "hub-strat"}
                         {:kgmem fixture-store :seed-ids [] :depth 1})]
      (is (r/ok? res))
      (is (= [] (:ok res))))))

(deftest search-no-kgmem-returns-err
  (testing "Without an IKGMem (default unset), search returns structured err"
    (binding [kgmem/*kgmem* nil]
      (let [res (ls/search {:hub "hub-strat"} {:seed-ids ["hub-strat"]})]
        (is (r/err? res))
        (is (= :logic-search/no-kgmem (:error res)))))))

;; =============================================================================
;; Property — results are always a subset of the window
;; =============================================================================

(def gen-spec
  (gen/let [tags (gen/vector (gen/elements ["fp" "architecture" "slap"
                                             "onion" "cppb" "ddd"])
                              0 3)
            type (gen/elements [nil :principle :convention :decision])
            hub  (gen/elements [nil "hub-strat"])]
    (cond-> {}
      (seq tags) (assoc :tags tags)
      type       (assoc :type type)
      hub        (assoc :hub hub))))

(defspec logic-search-result-subset-of-window 50
  (prop/for-all [spec gen-spec]
    (let [seeds      ["hub-strat" "child-cppb" "child-acd"]
          depth      2
          res        (ls/search spec {:kgmem fixture-store
                                       :seed-ids seeds :depth depth})
          window     (kgmem/mem-window fixture-store seeds depth)]
      (and (r/ok? res)
           (every? window (:ok res))))))

;; =============================================================================
;; Property — idempotent under repeated run
;; =============================================================================

(defspec logic-search-idempotent 50
  (prop/for-all [spec gen-spec]
    (let [opts {:kgmem fixture-store :seed-ids ["hub-strat"] :depth 2}
          a    (:ok (ls/search spec opts))
          b    (:ok (ls/search spec opts))]
      (= (set a) (set b)))))

;; =============================================================================
;; Property — search returns distinct ids (no need for caller dedup)
;; =============================================================================

(defspec logic-search-returns-distinct 50
  (prop/for-all [spec gen-spec]
    (let [res (:ok (ls/search spec {:kgmem fixture-store
                                     :seed-ids ["hub-strat"] :depth 2}))]
      (= (count res) (count (distinct res))))))

;; =============================================================================
;; ISP — IKGMem surface is exactly 5 methods
;; =============================================================================

(deftest ikgmem-surface-bound
  (testing "IKGMem exposes precisely the 5 segregated methods"
    (let [methods (-> kgmem/IKGMem :sigs keys set)]
      (is (= #{:mem-tags-of :mem-edges-from :mem-edges-to :mem-meta :mem-window}
             methods)
          "If you need a 6th method, ask: does logic-search actually need it,
           or does this belong on a separate protocol (ISP)?"))))

;; =============================================================================
;; DIP — relations + logic-search must not import concrete stores
;; =============================================================================

(deftest dip-no-concrete-imports
  (testing "relations + logic-search depend only on IKGMem"
    (doseq [ns-sym '[hive-knowledge.memory.relations
                     hive-knowledge.memory.logic-search]]
      (require ns-sym)
      (let [requires (->> (ns-aliases ns-sym)
                          vals
                          (map (comp str ns-name)))
            forbidden ["datahike" "datalevin" "datascript"
                       "hive-mcp.knowledge-graph" "hive-mcp.protocols"]]
        (doseq [r requires]
          (doseq [bad forbidden]
            (is (not (clojure.string/includes? r bad))
                (str ns-sym " must not depend on " bad
                     " — break DIP. Found: " r))))))))

;; =============================================================================
;; Supersession — a corrected entry must not come back as fact
;;
;; Edge direction is the whole game: newer --:supersedes--> older. Reversing it
;; suppresses the CORRECTION and serves the ERROR, so direction is asserted from
;; both ends.
;; =============================================================================

(def supersession-facts
  {:tags  {"wrong"     #{"sigsegv" "jdk"}
           "corrected" #{"sigsegv" "lmdb"}
           "sibling"   #{"sigsegv"}
           "hub"       #{"sigsegv"}}
   :edges [{:from "corrected" :to "wrong" :relation :supersedes}
           {:from "sibling"   :to "hub"   :relation :refines}
           {:from "corrected" :to "hub"   :relation :refines}]
   :meta  {"wrong"     {:type :note :scope :global}
           "corrected" {:type :note :scope :global}
           "sibling"   {:type :note :scope :global}
           "hub"       {:type :note :scope :global}}})

(def supersession-store (kgmem/->in-mem supersession-facts))

(def supersession-window ["wrong" "corrected" "sibling" "hub"])

(deftest superseded-goal-reads-the-incoming-edge
  (testing "true for the node the :supersedes edge points AT"
    (is (seq (l/run 1 [q] (rel/superseded* supersession-store "wrong")))))
  (testing "false for the node it points FROM — the correction is not the error"
    (is (empty? (l/run 1 [q] (rel/superseded* supersession-store "corrected")))))
  (testing "an inbound :refines is not supersession"
    (is (empty? (l/run 1 [q] (rel/superseded* supersession-store "hub"))))))

(deftest search-goal-suppresses-superseded-by-default
  (testing "the correction is returned; the entry it corrected is not"
    (let [hits (set (l/run* [q] (ls/search-goal supersession-store {}
                                                supersession-window q)))]
      (is (contains? hits "corrected"))
      (is (not (contains? hits "wrong")))
      (is (contains? hits "sibling"))
      (is (contains? hits "hub")))))

(deftest search-goal-include-superseded-is-opt-in
  (testing "history stays reachable for audit callers"
    (let [hits (set (l/run* [q] (ls/search-goal supersession-store
                                                {:include-superseded? true}
                                                supersession-window q)))]
      (is (= (set supersession-window) hits)))))

(deftest search-goal-suppression-composes-with-other-filters
  (testing "a tag filter matching the superseded entry still excludes it"
    (let [hits (set (l/run* [q] (ls/search-goal supersession-store
                                                {:tags ["sigsegv"]}
                                                supersession-window q)))]
      (is (not (contains? hits "wrong")))
      (is (contains? hits "corrected")))))

(deftest graph-expansion-reaches-the-superseded-entry
  (testing "mem-window pulls the superseded entry in via the :supersedes edge itself,
            which is why suppression must be a filter and not merely a ranking tweak"
    (let [window (set (kgmem/mem-window supersession-store ["corrected"] 1))]
      (is (contains? window "wrong")))))

;; =============================================================================
;; Edge tiers — a co-access coincidence must not promote its neighbour
;;
;; The KG mixes ~17k hand-authored edges with ~1.36M machine ones. mem-window is
;; the ONLY grounding for logic-search's q, and smart-search promotes
;; window-minus-seeds into user results — so an untiered BFS lets one
;; :co-accessed edge off any vanilla hit drag an unrelated entry into the answer.
;; =============================================================================

(def tier-facts
  {:tags  {"seed" #{"t"} "coincidence" #{"t"} "synthetic" #{"t"}
           "claim" #{"t"} "structure" #{"t"} "loose" #{"t"}}
   :edges [{:from "seed" :to "coincidence" :relation :co-accessed}   ; statistical
           {:from "seed" :to "synthetic"   :relation :projects-to}   ; statistical
           {:from "seed" :to "loose"       :relation :relates}       ; statistical (open predicate)
           {:from "seed" :to "claim"       :relation :implements}    ; curated
           {:from "seed" :to "structure"   :relation :depends-on}]   ; derived
   :meta  {"seed"        {:type :note :scope :global}
           "coincidence" {:type :note :scope :global}
           "synthetic"   {:type :note :scope :global}
           "claim"       {:type :note :scope :global}
           "structure"   {:type :note :scope :global}
           "loose"       {:type :note :scope :global}}})

(def tier-store (kgmem/->in-mem tier-facts))

(deftest mem-window-gates-statistical-edges
  (testing "curated + derived edges expand by default"
    (let [w (set (kgmem/mem-window tier-store ["seed"] 1))]
      (is (contains? w "claim")     ":implements is curated")
      (is (contains? w "structure") ":depends-on is derived — real code structure")))
  (testing "statistical edges do NOT expand by default — the acceptance criterion"
    (let [w (set (kgmem/mem-window tier-store ["seed"] 1))]
      (is (not (contains? w "coincidence")) ":co-accessed is batch-recall co-occurrence")
      (is (not (contains? w "synthetic"))   ":projects-to is a synthetic projection")
      (is (not (contains? w "loose"))       ":relates is the open free-text predicate"))))

(deftest mem-window-statistical-is-opt-in
  (testing "a caller that wants the full graph asks for it explicitly"
    (let [w (set (kgmem/mem-window tier-store ["seed"] 1
                                   {:tiers #{:curated :derived :statistical}}))]
      (is (contains? w "coincidence"))
      (is (contains? w "synthetic"))
      (is (contains? w "loose")))))

(deftest mem-window-tiers-thread-through-logic-search
  (testing "ls/search :tiers reaches the window"
    (let [gated (ls/search {} {:kgmem tier-store :seed-ids ["seed"] :depth 1})
          open  (ls/search {} {:kgmem tier-store :seed-ids ["seed"] :depth 1
                               :tiers #{:curated :derived :statistical}})]
      (is (r/ok? gated))
      (is (not (contains? (set (:ok gated)) "coincidence")))
      (is (contains? (set (:ok open)) "coincidence")))))

(deftest source-type-cannot-launder-an-edge-upward
  (testing "an edge stamped :manual but carrying a statistical relation stays gated"
    (let [store (kgmem/->in-mem
                 {:edges [{:from "a" :to "b" :relation :co-accessed :source-type :manual}]
                  :meta  {"a" {:type :note} "b" {:type :note}}})]
      (is (not (contains? (set (kgmem/mem-window store ["a"] 1)) "b")))))
  (testing "a machine-written :implements is :derived — still inside the default gate"
    (let [store (kgmem/->in-mem
                 {:edges [{:from "a" :to "b" :relation :implements :source-type :automated}]
                  :meta  {"a" {:type :note} "b" {:type :note}}})]
      (is (contains? (set (kgmem/mem-window store ["a"] 1)) "b"))))
  (testing "a co-access-sourced :refines is demoted to statistical and gated out"
    (let [store (kgmem/->in-mem
                 {:edges [{:from "a" :to "b" :relation :refines :source-type :co-access}]
                  :meta  {"a" {:type :note} "b" {:type :note}}})]
      (is (not (contains? (set (kgmem/mem-window store ["a"] 1)) "b"))))))

(deftest tier-gate-does-not-revert-suppression
  (testing "the :supersedes edge is curated, so the correction still reaches the
            entry it corrected — KG-P1-SUPPRESSION-AUDIT's premise survives"
    (is (contains? (set (kgmem/mem-window supersession-store ["corrected"] 1))
                   "wrong"))))
