;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.memory.search-answer
  "The answer of `memory search` as data, and what it says about the
   enrichment. Pure."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(defn parse
  "The search answer in an MCP RESPONSE, or nil when the response is an error
   or not a search answer."
  [response]
  (when (and (map? response) (not (:isError response)) (string? (:text response)))
    (let [answer (r/rescue nil (json/read-str (:text response) :key-fn keyword))]
      (when (and (map? answer) (:results answer) (:query answer))
        answer))))

(defn superseded-checked?
  "True when the search handler already left superseded entries out of ANSWER."
  [answer]
  (= "filtered" (get-in answer [:superseded :status])))

(defn enrichment
  "What an answer says about its enrichment, from OUTCOME, the Result of the
   step: :enriched, :partial when a source failed or was late, :timeout or
   :failed. Every status but :enriched carries a :reason."
  [outcome timeout-ms]
  (let [late (get-in outcome [:ok :late])]
    (cond
      (= :weave/timeout (:error outcome))
      {:status :timeout
       :reason (str "The enrichment did not finish within " timeout-ms
                    " ms. These are the store's results.")}

      (r/err? outcome)
      {:status :failed
       :reason (str "The enrichment failed (" (or (:message outcome) (:error outcome))
                    "). These are the store's results.")}

      (seq late)
      {:status :partial
       :reason (str "No answer from: " (str/join ", " late) ".")}

      :else {:status :enriched})))

(defn render
  "ANSWER with ROWS as its results and with what ENRICHMENT, the floor and the
   warnings say. FOUND is how many rows the store answered."
  [answer {:keys [rows found enrichment warnings floor dropped]}]
  (cond-> (assoc answer
                 :results rows
                 :count (count rows)
                 :vanilla-count found
                 :enriched? (contains? #{:enriched :partial} (:status enrichment))
                 :enrichment enrichment)
    floor          (assoc :relevance-floor floor :floor-dropped dropped)
    (seq warnings) (assoc :warnings (vec warnings))))

(def Enrichment
  [:map {:closed true}
   [:status [:enum :enriched :partial :timeout :failed]]
   [:reason {:optional true} :string]])

(m/=> parse [:=> [:cat :any] [:maybe :map]])
(m/=> superseded-checked? [:=> [:cat [:maybe :map]] :boolean])
(m/=> enrichment [:=> [:cat :map pos-int?] Enrichment])
(m/=> render [:=> [:cat :map [:map
                              [:rows [:sequential :map]]
                              [:found nat-int?]
                              [:enrichment Enrichment]
                              [:warnings {:optional true} [:maybe [:sequential :string]]]
                              [:floor {:optional true} [:maybe number?]]
                              [:dropped {:optional true} [:maybe nat-int?]]]]
              :map])
