;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.memory.tools-schema-test
  "Freeze guard for the WINNING `memory` tool-def (KG-P2-RELATES-DEAD).

   hive-knowledge's memory supertool overrides hive-mcp's core `memory` via
   last-write-wins, so THIS tool-def is the one agents actually see. It
   snapshots core's schema. Core's `relation` enum is registry-backed and only
   resolves at ADVERTISEMENT time; snapshotting core in a `def` at ns-load
   re-freezes that enum here and re-kills the OPEN :relates relation.

   NOTE: this test's classpath pins hive-mcp to the deps.edn version, not the
   local sibling source the live server loads. So it asserts the invariant
   'addon mirrors whatever core advertises, at call time' rather than the
   concrete enum contents — those are asserted in hive-mcp's
   memory-tool-schema-test, against the real advertised tool list."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-knowledge.memory.tools :as mem-tools]
            [hive-mcp.knowledge-graph.schema :as kg-schema]))

(defn- core-props
  "Core memory schema properties as core advertises them right now."
  []
  (if-let [f (requiring-resolve 'hive-mcp.tools.consolidated.memory/tool-defs)]
    (-> (f) first :inputSchema :properties)
    (-> @(requiring-resolve 'hive-mcp.tools.consolidated.memory/tool-def)
        :inputSchema :properties)))

(defn- addon-props []
  (-> (mem-tools/tool-defs) first :inputSchema :properties))

(deftest addon-memory-tool-defs-is-a-fn
  (testing "tool-defs is a fn, not a ns-load snapshot"
    (is (fn? @(resolve 'hive-knowledge.memory.tools/tool-defs)))))

(deftest addon-memory-tool-mirrors-core-schema
  (let [seal-props @#'mem-tools/seal-properties
        merge-prop @#'mem-tools/merge-property
        core       (core-props)
        addon      (addon-props)]
    (testing "addon schema = core's advertised schema + include_kg + the write-side seal params"
      (is (= (merge-with merge-prop
                         (assoc core "include_kg" (get addon "include_kg"))
                         seal-props)
             addon)))

    (testing "the write-side seal params are exactly sealed, hint and content_file"
      (is (= #{"sealed" "hint" "content_file"} (set (keys seal-props)))))

    (testing "a param core also declares keeps core's type and enum first"
      (doseq [k (filter (set (keys core)) (keys seal-props))
              :let [c (get core k) a (get addon k)]]
        (is (= (:type c) (:type a)) k)
        (is (= (:enum c) (take (count (:enum c)) (:enum a))) k))))

  (testing "include_kg extension survives"
    (is (contains? (addon-props) "include_kg")))

  (testing "the sealing verbs are no longer memory params: they are the cloak tool's"
    (is (not-any? (set (keys @#'mem-tools/seal-properties)) ["reveal_to" "layers" "enclave" "tier"]))))

(deftest addon-memory-relation-enum-is-not-frozen
  (testing "a relation type registered after ns-load still mirrors core"
    (let [probe :kg-p2-addon-probe
          exts  @(requiring-resolve 'hive-mcp.knowledge-graph.schema/relation-type-extensions)]
      (try
        (kg-schema/register-relation-type! probe)
        (is (= (get-in (core-props) ["relation" :enum])
               (get-in (addon-props) ["relation" :enum]))
            "addon tool-def snapshots core at ns-load — its relation enum is frozen")
        (finally
          (swap! exts disj probe))))))
