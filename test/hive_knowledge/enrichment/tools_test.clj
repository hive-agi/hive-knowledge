(ns hive-knowledge.enrichment.tools-test
  "Facets for the enrich supertool dispatcher over its `m/=>` contract:
   every command answers one MCP text item; unknown commands and a missing
   query are errors, never throws."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.enrichment.tools :as et]
            [hive-schemas.test :as hst]
            [hive-test.mutation :as mut]))

(def ^:private Params
  "Tool args that stay off the host: help, unknown commands, enrich without
   a query, context-for-task without ids."
  [:map
   ["command" [:enum "help" "nope" "enrich" "context-for-task"]]
   ["scope" {:optional true} [:string {:min 1 :max 10}]]])

(hst/deftrifecta-from-schema handle-enrichment-law
  hive-knowledge.enrichment.tools/handle-enrichment
  {:in        [:cat Params]
   :out       et/ToolResponse
   :rel       (fn [[p] out]
                (let [text (get-in out [:content 0 :text])]
                  (case (get p "command")
                    "help"             (str/includes? text "context-for-task")
                    "nope"             (and (:isError out) (str/includes? text "Unknown command"))
                    "enrich"           (str/includes? text "Provide 'query'")
                    "context-for-task" (str/includes? text "task_id"))))
   :num-tests 40})

(deftest keyword-and-string-keys-dispatch-alike
  (is (= (et/handle-enrichment {"command" "help"})
         (et/handle-enrichment {:command "help"}))))

(mut/deftest-mutations dispatch-mutants-are-caught
  hive-knowledge.enrichment.tools/handle-enrichment
  [["unknown command reads as success"
    (fn [_] {:content [{:type "text" :text "{\"error\":\"Unknown command: nope\"}"}]})]
   ["help answers nothing" (fn [_] {:content [{:type "text" :text "{}"}]})]]
  (fn []
    (testing "help lists both commands; unknown is an error"
      (is (str/includes? (get-in (et/handle-enrichment {"command" "help"}) [:content 0 :text]) "enrich"))
      (is (true? (:isError (et/handle-enrichment {"command" "nope"})))))))
