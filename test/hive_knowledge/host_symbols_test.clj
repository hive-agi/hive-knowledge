(ns hive-knowledge.host-symbols-test
  "Soft resolution buys load-time independence from the host and costs a
   compile-time check: a host symbol that was renamed, moved or mistyped no
   longer fails to compile, it degrades quietly and forever, and the only
   symptom is a feature that stopped working.

   This suite runs WITH the host on the classpath, so every symbol the
   hive-knowledge.host.* namespaces name must resolve. That restores the check
   the require used to give for free."
  (:require [clojure.test :refer [deftest is]]
            [hive-addon.host :as host]
            [hive-knowledge.host.catchup]
            [hive-knowledge.host.ext]
            [hive-knowledge.host.kg]
            [hive-knowledge.host.llm]
            [hive-knowledge.host.swarm]
            [hive-knowledge.host.memory-store]))

(def ^:private host-namespaces
  '[hive-knowledge.host.catchup
    hive-knowledge.host.ext
    hive-knowledge.host.kg
    hive-knowledge.host.llm
    hive-knowledge.host.memory-store
    hive-knowledge.host.swarm])

(deftest every-declared-host-symbol-resolves-test
  (let [declared (into {} (map (juxt identity host/declared-symbols)) host-namespaces)]
    (is (every? seq (vals declared))
        (str "each host namespace should declare at least one symbol: " declared))
    (is (= {} (host/unresolvable host-namespaces))
        "a symbol that does not resolve with the host present is a rename or a typo, not an absent host")))
