(ns hive-knowledge.agent.memory-interceptors-contract-test
  "Schema-driven facets for `agent.memory-interceptors/drop-snippet-rows`
   and a golden over the two interceptors' shapes and effects on a ctx."
  (:require [clojure.data.json :as json]
            [hive-knowledge.agent.memory-interceptors :as mi]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(def ^:private Row [:map [:id [:enum "1" "2" "3"]] [:type [:enum "snippet" "note" "axiom"]]])

(def ^:private TextIn
  ;; a query array, a search map, or text that is neither: the JSON shapes are
  ;; generated as data and printed, so every branch is reached
  [:cat
   [:or
    [:string {:gen/schema [:vector {:gen/max 5} Row] :gen/fmap json/write-str}]
    [:string {:gen/schema [:map [:results [:vector {:gen/max 5} Row]]] :gen/fmap json/write-str}]
    [:enum "not json" "{\"x\":1}" "42"]]
   [:maybe [:int {:min 1 :max 4}]]])

(defn- keep-rows [rows limit]
  (cond->> (remove #(= "snippet" (get % "type")) rows) limit (take limit) true vec))

(hst/deftrifecta-from-schema drop-snippet-rows-law
  hive-knowledge.agent.memory-interceptors/drop-snippet-rows
  {:in          TextIn
   :out         [:maybe :string]
   :rel         (fn [[text limit] out]
                  (let [parsed (try (json/read-str text) (catch Exception _ nil))]
                    (cond
                      (sequential? parsed)
                      (= (json/read-str out) (keep-rows parsed limit))
                      (and (map? parsed) (sequential? (get parsed "results")))
                      (= (json/read-str out) (update parsed "results" keep-rows limit))
                      :else (nil? out))))
   :golden-path "test/golden/agent/memory-interceptors-drop-snippets.edn"
   :num-tests   200})

(deftest-golden interceptors-golden
  "test/golden/agent/memory-interceptors.edn"
  (let [carto  (mi/carto-filter-interceptor)
        track  (mi/memory-tracking-interceptor)
        before (fn [params] (get-in ((:before carto) {:coeffects {:event [:memory/query params]}})
                                    [:coeffects :event 1]))
        resp   {:text (json/write-str [{:id "1" :type "snippet"} {:id "2" :type "note"}
                                       {:id "3" :type "axiom"}])}
        after  ((:after carto) {::mi/post-filter? true ::mi/orig-limit 1
                                :effects {:mcp-response resp}})]
    {:ids              [(:id carto) (:id track)]
     :untyped          (before {:limit 10})
     :snippet          (before {:type "snippet"})
     :note             (before {:type "note"})
     :carto-requested  (before {:tags ["carto"]})
     :post-filtered    (get-in after [:effects :mcp-response :text])
     :track-passes-ctx ((:after track) {:coeffects {:event [:memory/other {}]}})}))
