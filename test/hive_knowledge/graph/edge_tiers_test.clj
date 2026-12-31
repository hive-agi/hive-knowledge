(ns hive-knowledge.graph.edge-tiers-test
  "Provenance tiers — the gate that keeps machine noise out of graph expansion.

   The load-bearing property is FAIL CLOSED: anything we cannot positively
   classify as an assertion is :statistical, hence inert by default."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.graph.edge-tiers :as et]))

(deftest relation-tiers-cover-the-core-vocabulary
  (testing "author assertions are :curated"
    (is (= :curated (et/tier-of :implements)))
    (is (= :curated (et/tier-of :supersedes)))
    (is (= :curated (et/tier-of :refines)))
    (is (= :curated (et/tier-of :contradicts)))
    (is (= :curated (et/tier-of :applies-to))))
  (testing "code-analysis output is :derived — machine, but from real structure"
    (is (= :derived (et/tier-of :depends-on)))
    (is (= :derived (et/tier-of :derived-from))))
  (testing "co-occurrence and projections are :statistical"
    (is (= :statistical (et/tier-of :co-accessed)))
    (is (= :statistical (et/tier-of :projects-to))))
  (testing ":relates is the OPEN free-text predicate — a catch-all, not an
            assertion of provenance, so it does not get expansion trust"
    (is (= :statistical (et/tier-of :relates)))))

(deftest unknown-relations-fail-closed
  (testing "a relation nobody registered cannot silently pull nodes into a window"
    (is (= :statistical (et/tier-of :some-future-relation)))
    (is (= :statistical (et/tier-of nil)))
    (is (not (et/expansion-edge? {:relation :some-future-relation})))))

(deftest source-type-and-relation-compose-by-least-trust
  (testing "source-type can DEMOTE a relation"
    (is (= :derived (et/tier-of :implements :automated))
        "a carto-generated :implements is not an author's claim")
    (is (= :statistical (et/tier-of :refines :co-access))
        "a co-access-sourced edge is statistical whatever it calls itself"))
  (testing "source-type can NOT PROMOTE a relation"
    (is (= :statistical (et/tier-of :co-accessed :manual))
        "stamping :manual on a co-access edge must not launder it upward"))
  (testing "an absent source-type is no signal — the relation decides alone"
    (is (= :curated (et/tier-of :implements nil)))
    (is (= :curated (et/tier-of :implements)))
    (is (= :curated (et/tier-of :implements :bogus-source))
        "an unrecognised source-type is nil-signal, not a demotion")))

(deftest edge-tier-reads-both-edge-shapes
  (is (= :curated (et/edge-tier {:relation :refines :to "x"})))
  (is (= :statistical (et/edge-tier {:kg-edge/relation :co-accessed})))
  (is (= :derived (et/edge-tier {:kg-edge/relation :implements
                                 :kg-edge/source-type :automated}))))

(deftest default-expansion-gate
  (is (= #{:curated :derived} et/default-expansion-tiers))
  (is (et/expansion-edge? {:relation :supersedes}))
  (is (et/expansion-edge? {:relation :depends-on}))
  (is (not (et/expansion-edge? {:relation :co-accessed})))
  (is (not (et/expansion-edge? {:relation :projects-to})))
  (testing "an explicit tier set overrides the default"
    (is (et/expansion-edge? {:relation :co-accessed}
                            #{:curated :derived :statistical}))
    (is (not (et/expansion-edge? {:relation :depends-on} #{:curated})))))

(deftest statistical-relations-is-the-traverse-gate
  (is (= #{:co-accessed :projects-to :relates} (et/statistical-relations))))

(deftest addon-relations-can-register-their-tier
  (testing "the relation vocabulary is open (schema/register-relation-type!),
            so the tier map must be extensible at the same seam"
    ;; The extension registry is process-global; snapshot/restore it so this
    ;; test cannot leak :addon-guess into statistical-relations-is-the-traverse-gate.
    (let [reg      @#'et/relation-tier-extensions
          snapshot @reg]
      (try
        (is (= :statistical (et/tier-of :addon-guess)) "unregistered ⇒ inert")
        (et/register-relation-tier! :addon-guess :curated)
        (is (= :curated (et/tier-of :addon-guess)))
        (is (et/expansion-edge? {:relation :addon-guess}))
        (finally (reset! reg snapshot))))))
