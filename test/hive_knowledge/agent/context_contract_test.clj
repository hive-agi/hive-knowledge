(ns hive-knowledge.agent.context-contract-test
  "Schema-driven facets for `agent.context/extract-domain-keywords`."
  (:require [clojure.string :as str]
            [hive-schemas.test :as hst]
            [hive-knowledge.agent.context]))

(def ^:private TaskIn
  [:maybe
   [:or
    [:enum "" "Fix hive-mcp.knowledge-graph.queries resolve-seeds traversal"
     "Add the cross-pollination-score to enrichment" "the a an of"]
    [:string {:gen/max 60}]]])

(hst/deftrifecta-from-schema extract-domain-keywords-law
  hive-knowledge.agent.context/extract-domain-keywords
  {:in          TaskIn
   :out         [:maybe [:vector {:max 20} :string]]
   ;; nil for an empty task; otherwise distinct lowercase strings, each one
   ;; occurring in the lowercased task
   :rel         (fn [task out]
                  (if (empty? task)
                    (nil? out)
                    (and (= out (distinct out))
                         (every? #(str/includes? (str/lower-case task) %) out))))
   :golden-path "test/golden/agent/context-keywords.edn"
   :num-tests   300})
