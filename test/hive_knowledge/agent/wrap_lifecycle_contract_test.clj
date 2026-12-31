(ns hive-knowledge.agent.wrap-lifecycle-contract-test
  "Golden over the wrap-lifecycle host-var wrapper. It installs through
   `lifecycle.wrap-var`, which answers nil when the host var does not
   resolve. hive-mcp IS on the test classpath, so the golden pins the real
   answer for a first install and a re-wrap (re-wrapped from the stashed
   original, that seam's documented hot-reload behaviour). The var is
   restored afterwards.

   The wrapped behaviour itself is not exercised: it needs the host's
   handle-wrap-crystallize plus a KG, and there is no port to stub them
   through (seam gap, see the batch report)."
  (:require [hive-knowledge.agent.wrap-lifecycle :as wl]
            [hive-knowledge.lifecycle.wrap-var :as wv]
            [hive-test.golden :refer [deftest-golden]]))

(defn- install-and-restore [sym install!]
  (let [v (requiring-resolve sym)]
    (try
      [(install!) (install!)]
      (finally (when v (wv/unwrap-root! v))))))

(deftest-golden wrap-lifecycle-install-golden
  "test/golden/agent/wrap-lifecycle-install.edn"
  (install-and-restore 'hive-mcp.tools.crystal/handle-wrap-crystallize
                       wl/wrap-crystallize-with-lifecycle!))
