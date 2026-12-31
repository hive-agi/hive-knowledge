(ns hive-knowledge.dsl.multi-hooks-test
  "Shape + invariant tests for the `:multi/*` IAddon contributions owned by
   `hive.knowledge`. End-to-end registration is exercised at the hive-mcp
   integration layer; these tests guard the data shape so the addon never
   sends a malformed entry to multi.registry."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.dsl.multi-hooks :as mh]
            [malli.core :as m]))

(def all-verbs
  (concat mh/kg-verbs mh/enrich-verbs mh/carto-verbs))

(deftest contributions-shape
  (testing "top-level keys are hook keys: :multi/* (registry entries) or :op-schema/* (schema bundles)"
    (is (every? #(contains? #{"multi" "op-schema"} (namespace %))
                (keys mh/contributions))))
  (testing "every :op-schema/* value is a bundle of qualified-kw -> valid malli schema"
    (doseq [[k bundle] mh/contributions
            :when (= "op-schema" (namespace k))]
      (is (map? bundle))
      (is (every? qualified-keyword? (keys bundle)))
      (doseq [[op-k s] bundle]
        (is (some? (m/schema s))
            (str op-k " must compile as a malli schema")))))
  (testing "verb entries"
    (doseq [v all-verbs]
      (is (string? (:code v)))
      (is (<= 1 (count (:code v)) 3))
      (is (string? (:tool v)))
      (is (string? (:command v)))
      (is (not= "" (:tool v)))
      (is (not= "" (:command v)))))
  (testing "alias entries"
    (doseq [a mh/param-aliases]
      (is (string? (:short a)))
      (is (= 1 (count (:short a))))
      (is (keyword? (:full a))))))

(deftest no-duplicate-codes
  (testing "verb codes are unique within hive.knowledge contributions"
    (let [codes (map :code all-verbs)]
      (is (= (count codes) (count (distinct codes)))
          (str "duplicates: " (pr-str (frequencies codes))))))
  (testing "alias shorts are unique"
    (let [shorts (map :short mh/param-aliases)]
      (is (= (count shorts) (count (distinct shorts)))))))

(deftest no-collision-with-core-verbs
  (testing "no overlap with hive-mcp.dsl.verbs/verb-table (require deferred)"
    (when-let [core-table (try (require 'hive-mcp.dsl.verbs)
                               (some-> (find-var 'hive-mcp.dsl.verbs/verb-table) deref)
                               (catch Throwable _ nil))]
      (let [core-codes (set (keys core-table))
            hk-codes   (set (map :code all-verbs))]
        (is (empty? (set/intersection core-codes hk-codes))
            (str "collisions: " (set/intersection core-codes hk-codes)))))))

(deftest no-alias-collision-with-core
  (testing "no overlap with hive-mcp.dsl.verbs/param-aliases"
    (when-let [core-aliases (try (require 'hive-mcp.dsl.verbs)
                                 (some-> (find-var 'hive-mcp.dsl.verbs/param-aliases) deref)
                                 (catch Throwable _ nil))]
      (let [core-shorts (set (keys core-aliases))
            hk-shorts   (set (map :short mh/param-aliases))]
        (is (empty? (set/intersection core-shorts hk-shorts))
            (str "collisions: " (set/intersection core-shorts hk-shorts)))))))

(deftest tool-coverage
  (testing "every contributed verb references a tool the addon actually owns"
    (let [allowed-tools #{"kg" "memory" "enrich" "carto" "codebase-map"
                          "read_file" "file_write" "grep" "glob_files"}
          tools-used    (set (map :tool all-verbs))]
      (is (set/subset? tools-used allowed-tools)
          (str "stray tools: " (set/difference tools-used allowed-tools))))))
