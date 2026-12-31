(ns hive-knowledge.lsp-inference.tools-test
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.lsp-inference.tools :as tools]))

(defn- parse-text [result]
  (json/read-str (:text result) :key-fn keyword))

(deftest overview-command-schema-test
  (testing "analysis exposes overview and not the carto tool name"
    (let [enum (set (get-in tools/tool-def [:inputSchema :properties "command" :enum]))]
      (is (contains? enum "overview"))
      (is (not (contains? enum "codebase-overview")))
      (is (not (contains? enum "codebase-map"))))))

(deftest codebase-map-is-not-analysis-command-test
  (testing "analysis codebase-map does not mask the top-level carto tool"
    (let [parsed (parse-text (tools/handle-knowledge {:command "codebase-map"}))]
      (is (re-find #"Unknown command: codebase-map" (:error parsed)))
      (is (re-find #"overview" (:error parsed))))))
