(ns hive-knowledge.audit.tools.contract-test
  "Golden over the audit MCP boundary on its LSP-unavailable degradation path
   (an unknown scope resolves no LSP data, so only the pure pipeline runs)."
  (:require [clojure.string :as str]
            [hive-knowledge.audit.tools :as tools]
            [hive-test.golden :refer [deftest-golden]]))

(deftest-golden degraded-audit-response
  "test/golden/audit/tools/degraded.edn"
  (let [r (tools/handle-audit {:scope "covf-no-such-project" :detectors "lint" :budget 800})]
    {:type     (:type r)
     :partial? (str/includes? (:text r) "partial audit only")
     :report?  (str/includes? (:text r) "Health Report: covf-no-such-project")}))
