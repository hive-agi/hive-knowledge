(ns hive-knowledge.graph.navigate.lookup-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-knowledge.graph.navigate.lookup :as lookup]
            [hive-test.trifecta :refer [deftrifecta]]))

(deftest node-preview-accepts-structured-content
  (with-redefs [lookup/get-entry
                (constantly {:type "note"
                             :tags ["kanban" "todo"]
                             :content {:task-type "kanban"
                                       :title "Structured task"}})]
    (let [preview (lookup/node-preview "task-1")]
      (is (= "task-1" (:id preview)))
      (is (= ["kanban" "todo"] (:tags preview)))
      (is (string? (:preview preview)))
      (is (re-find #"Structured task" (:preview preview))))))

;; =============================================================================
;; proxy-to-core — routes into hive-mcp.tools.kg primitives through an
;; injected, soft resolver (no consolidated.kg, no live host on the path).
;; =============================================================================

(defn- stub-resolver
  "Resolver port: every handler name resolves to a fn echoing who was called."
  [fn-name]
  (fn [params] {:handler fn-name :command (:command params)}))

(defn route
  "Handler name `proxy-to-core` reaches for COMMAND, or :unavailable."
  [command]
  (let [out (lookup/proxy-to-core stub-resolver {:command command})]
    (or (:handler out) :unavailable)))

(deftrifecta proxy-to-core-routes-to-tools-kg
  hive-knowledge.graph.navigate.lookup-test/route
  {:golden-path "test/golden/graph/navigate/proxy-to-core-route.edn"
   :cases {:path     "path"
           :edge     "edge"
           :stats    "stats"
           :keyword  :impact
           :unmapped "no-such-command"}
   :gen (gen/elements ["path" "edge" "stats" "impact" "context" "no-such-command"])
   :pred #(or (= :unavailable %)
              (and (string? %) (str/starts-with? % "handle-kg-")))
   :num-tests 30
   :mutations [["always-unavailable" (fn [_] :unavailable)]
               ["wrong-handler" (fn [_] "handle-kg-nothing-like-it")]]
   :assert (fn []
             (is (= "handle-kg-find-path" (route "path")))
             (is (= "handle-kg-impact-analysis" (route :impact)))
             (is (= :unavailable (route "no-such-command"))))})

(deftest proxy-to-core-host-absent-is-an-error-result
  (testing "a resolver that finds nothing answers the soft error, never throws"
    (let [out (lookup/proxy-to-core (constantly nil) {:command "path"})]
      (is (= "text" (:type out)))
      (is (str/includes? (:text out) "Core KG handler not available")))))

(deftest proxy-to-core-passes-params-through
  (let [seen (atom nil)
        out  (lookup/proxy-to-core (fn [_] (fn [p] (reset! seen p) {:ok true}))
                                   {:command "path" :from_node "a" :to_node "b"})]
    (is (= {:ok true} out))
    (is (= {:command "path" :from_node "a" :to_node "b"} @seen))))

(deftest default-resolver-targets-tools-kg-not-consolidated
  (testing "the table only names handle-kg-* primitives of hive-mcp.tools.kg"
    (is (every? #(str/starts-with? % "handle-kg-") (vals lookup/core-kg-handler-names)))
    (is (contains? lookup/core-kg-handler-names "path"))))
