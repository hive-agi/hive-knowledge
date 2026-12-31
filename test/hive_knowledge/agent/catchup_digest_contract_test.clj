(ns hive-knowledge.agent.catchup-digest-contract-test
  "Golden over the catchup-digest host-var wrapper. It installs through
   `lifecycle.wrap-var`, which answers nil when the host var does not
   resolve. hive-mcp IS on the test classpath, so the golden pins the real
   answer for a first install and a re-wrap. The var is restored afterwards.

   The digest enrichment itself is not exercised: it needs the host's
   handle-native-catchup plus a KG, and there is no port to stub them
   through (seam gap, see the batch report)."
  (:require [hive-knowledge.agent.catchup-digest :as cd]
            [hive-knowledge.lifecycle.wrap-var :as wv]
            [hive-test.golden :refer [deftest-golden]]))

(defn- install-and-restore [sym install!]
  (let [v (requiring-resolve sym)]
    (try
      [(install!) (install!)]
      (finally (when v (wv/unwrap-root! v))))))

(deftest-golden catchup-digest-install-golden
  "test/golden/agent/catchup-digest-install.edn"
  (install-and-restore 'hive-mcp.tools.catchup/handle-native-catchup
                       cd/wrap-catchup-with-digest!))
