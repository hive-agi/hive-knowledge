(ns hive-knowledge.addon-tool-shape-test
  "Every tool this addon contributes must be callable by a model.

   A tool-def reaches an MCP client as one entry in tools/list. A model picks
   from that list by NAME and decides how to call it from the DESCRIPTION and
   the schema. An entry missing any of those is not a degraded tool, it is an
   entry the model can neither choose nor invoke, and it is published beside
   the working ones.

   Found 2026-09-04 by mounting the jar a paying customer receives, on a
   classpath with no host: 8 tools, 7 described, one with no :name and no
   :description at all.

   The mechanism was `memory/tools.clj` falling back to `[{}]` when core's
   tool-defs were absent. `extend-core` then decorated an EMPTY MAP into a
   tool-def carrying a schema and nothing else. Nothing caught it because the
   fallback only fires when hive-mcp is ABSENT, and it is present on every
   developer machine and in every test run of this repo. Only a customer's
   classpath reaches it.

   These tests assert the invariant directly, so the next such regression fails
   here rather than in somebody's editor after they paid for it."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.memory.tools :as mem-tools]))

(defn- describable?
  "Whether `t` carries everything a model needs to choose and call it."
  [t]
  (and (not (str/blank? (str (:name t))))
       (not (str/blank? (str (:description t))))
       (some? (:inputSchema t))))

(deftest memory-tool-defs-contribute-nothing-without-a-core-to-extend
  (testing "core absent: this tool EXTENDS core's memory tool, so with no core
            there is nothing to extend and the honest contribution is none"
    (with-redefs [hive-knowledge.memory.tools/core-tool-defs (constantly nil)]
      (is (= [] (mem-tools/tool-defs))
          "a fallback that decorates an empty map yields a tool-def with a
           schema, no :name and no :description, which is worse than absent
           because it reaches a model")))

  (testing "core present: its tool-defs are extended, one for one"
    (with-redefs [hive-knowledge.memory.tools/core-tool-defs
                  (constantly [{:name "memory"
                                :description "core memory"
                                :inputSchema {:type "object" :properties {}}}])]
      (let [out (mem-tools/tool-defs)]
        (is (= 1 (count out)))
        (is (describable? (first out)))
        (is (= "memory" (:name (first out))) "the core name survives extension")
        (is (contains? (get-in (first out) [:inputSchema :properties]) "include_kg")
            "and the extension is actually applied")))))

(deftest every-contributed-tool-is-callable-by-a-model
  (testing "whatever the sources, nothing nameless or undescribed ships"
    (with-redefs [hive-knowledge.memory.tools/core-tool-defs (constantly nil)]
      (let [defs (mem-tools/tool-defs)
            broken (remove describable? defs)]
        (is (empty? broken)
            (str "these contributed tool-defs cannot be used by a model: "
                 (pr-str (mapv #(select-keys % [:name :description]) broken))))))))
