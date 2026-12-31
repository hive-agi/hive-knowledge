;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.agent.memory-interceptors
  "Interceptor-based replacements for alter-var-root memory hooks.

   Provides two interceptors for the memory read-path event chain:

   1. **carto-filter** (:before) — Injects exclude_tags: [\"carto\"] into
      query/search params to suppress carto's generated :snippet forms.
      Skipped when the caller explicitly requests carto, and when the query is
      narrowed to a non-snippet type — no generated form can match there, so
      the tag exclusion would only drop hand-authored entries about carto.
      Replaces hive-knowledge.agent.carto-filter/wrap-all!.

   2. **memory-tracking** (:after) — Extracts entry IDs from :mcp-response
      and calls on-memory-accessed to populate the recall buffer.
      Replaces hive-knowledge.agent.memory-tracking/wrap-all!.

   Appended at post-init time, each behind a switch of its own that is off
   unless the operator sets it, and visible via ev/get-interceptors."
  (:require [clojure.data.json :as json]
            [taoensso.timbre :as log]
            [hive-dsl.result :refer [rescue]]
            [hive.events :as ev]
            [malli.core :as m]
            [hive-dsl.resolve :refer [try-resolve]]
            [hive-knowledge.memory.config :as memcfg]
            [hive-knowledge.memory.event-step :as event-step]))

;; =============================================================================
;; Carto-Filter Interceptor
;; =============================================================================

(defn- carto-requested?
  "True if the caller explicitly includes 'carto' in tags."
  [params]
  (let [tags (or (:tags params) (get params "tags"))]
    (some #(= "carto" %) tags)))

(defn- inject-exclude-carto
  "Inject exclude_tags [\"carto\"] into params. Pure."
  [params]
  (update params :exclude_tags (fnil conj []) "carto"))

(defn- generated-carto-in-scope?
  "True when carto's generated :snippet forms can appear in this result set,
   i.e. the caller did not narrow the query to a non-snippet type."
  [params]
  (let [t (or (:type params) (get params "type"))]
    (or (nil? t) (= "snippet" (name t)))))

(def over-fetch-factor
  "How many times the caller's :limit an UNTYPED read asks the store for, so
   that dropping carto's generated :snippet rows afterwards still fills it."
  5)

(defn- explicit-snippet?
  "True when the caller narrowed the read to type snippet."
  [params]
  (let [t (or (:type params) (get params "type"))]
    (and (some? t) (= "snippet" (name t)))))

(defn- params-limit [params]
  (let [l (or (:limit params) (get params "limit"))]
    (when (and (integer? l) (pos? l)) l)))

(defn- over-fetch
  "Multiply the read's :limit by `over-fetch-factor`, in whichever key
   spelling the caller used. Pure; params without a limit pass through."
  [params]
  (cond
    (integer? (:limit params))      (update params :limit * over-fetch-factor)
    (integer? (get params "limit")) (update params "limit" * over-fetch-factor)
    :else params))

(defn drop-snippet-rows
  "Post-filter an MCP read response TEXT: drop rows whose type is \"snippet\"
   and keep at most ORIG-LIMIT (nil keeps all). Handles both read shapes:
   a JSON array (query) and {\"results\": [...]} (search). Returns the new
   text, or nil when TEXT is not one of those shapes (leave it untouched)."
  [text orig-limit]
  (let [parsed (rescue nil (json/read-str text))
        keep-rows (fn [rows]
                    (cond->> (remove #(and (map? %) (= "snippet" (get % "type"))) rows)
                      orig-limit (take orig-limit)
                      true vec))]
    (cond
      (sequential? parsed) (json/write-str (keep-rows parsed))
      (and (map? parsed) (sequential? (get parsed "results")))
      (json/write-str (update parsed "results" keep-rows))
      :else nil)))

(defn- post-filter-response
  "The :after half: rewrite [:effects :mcp-response :text] through
   `drop-snippet-rows` when :before marked the read for post-filtering."
  [ctx]
  (let [{::keys [post-filter? orig-limit]} ctx
        response (get-in ctx [:effects :mcp-response])]
    (if (and post-filter?
             (map? response)
             (string? (:text response))
             (not (:isError response)))
      (if-let [text (drop-snippet-rows (:text response) orig-limit)]
        (assoc-in ctx [:effects :mcp-response :text] text)
        ctx)
      ctx)))

(defn carto-filter-interceptor
  "Create the carto-filter interceptor.
   Injects exclude_tags [\"carto\"] into event params only when carto's generated
   :snippet forms can reach the result set and the caller has not asked for
   carto explicitly; otherwise the params pass through untouched.

   An UNTYPED read gets no tag exclusion (that would hide every hand-authored
   carto-tagged axiom/decision from semantic recall). Instead :before
   over-fetches by `over-fetch-factor` and :after drops the snippet rows and
   truncates back to the caller's limit. A read narrowed to type snippet keeps
   the exclude_tags injection."
  []
  {:id    :carto-filter
   :before (fn [ctx]
             (let [params (get-in ctx [:coeffects :event 1])]
               (cond
                 (or (carto-requested? params)
                     (not (generated-carto-in-scope? params)))
                 ctx

                 (explicit-snippet? params)
                 (update-in ctx [:coeffects :event 1] inject-exclude-carto)

                 :else
                 (-> ctx
                     (assoc ::post-filter? true
                            ::orig-limit (params-limit params))
                     (update-in [:coeffects :event 1] over-fetch)))))
   :after post-filter-response})

;; =============================================================================
;; Memory-Tracking Interceptor
;; =============================================================================

(defn- parse-response-json
  "Parse the :text field of an MCP response. Returns nil on failure."
  [response]
  (rescue nil
    (when (and (map? response)
                   (string? (:text response))
                   (not (:isError response)))
          (json/read-str (:text response) :key-fn keyword))))

(defn- extract-ids
  "Extract entry IDs from a parsed MCP response based on event type."
  [response event-id]
  (let [parsed (parse-response-json response)]
    (case event-id
      :memory/query  (when (sequential? parsed) (->> parsed (keep :id) vec))
      :memory/search (when (map? parsed) (->> (:results parsed) (keep :id) vec))
      :memory/get    (when (and (map? parsed) (:id parsed) (not (:error parsed)))
                       [(:id parsed)])
      nil)))

(defn- track-access!
  "Call on-memory-accessed with extracted entry IDs. Non-fatal."
  [source entry-ids]
  (when (seq entry-ids)
    (try
      (when-let [hook (try-resolve 'hive-mcp.crystal.hooks/on-memory-accessed)]
        (hook {:entry-ids entry-ids :source source})
        (log/debug "memory-tracking interceptor: tracked" (count entry-ids) "ids from" source))
      (catch Exception e
        (log/debug "memory-tracking interceptor: track-access! failed:" (.getMessage e))))))

(defn memory-tracking-interceptor
  "Create the memory-tracking interceptor.
   Reads :mcp-response from effects after handler, extracts IDs, calls on-memory-accessed."
  []
  {:id    :memory-tracking
   :after (fn [ctx]
            (let [response (get-in ctx [:effects :mcp-response])
                  event-id (first (get-in ctx [:coeffects :event]))]
              (track-access! (name event-id) (extract-ids response event-id)))
            ctx)})

;; =============================================================================
;; Registration
;; =============================================================================

(defn register-interceptors!
  "Append carto-filter and memory-tracking to the memory read events, each
   behind its own switch, read for every event and off unless the operator sets
   it (`hive-knowledge.memory.config`). A missing event is a warning.
   Called as a post-init hook from hive-knowledge.init.

   Order matters: :after runs in REVERSE of :before, so memory-tracking is
   appended BEFORE carto-filter. carto-filter's :after then post-filters the
   response first and the recall buffer never records dropped snippet ids."
  ([] (register-interceptors! {:carto-filter? memcfg/carto-filter-enabled?
                               :tracking?     memcfg/access-tracking-enabled?}))
  ([{:keys [carto-filter? tracking?]}]
   (let [carto (event-step/switched carto-filter? (carto-filter-interceptor))
         track (event-step/switched tracking? (memory-tracking-interceptor))]
     ;; Carto filter on query and search only: a get reads one entry by id.
     (doseq [[event-id step] [[:memory/query track]
                              [:memory/search track]
                              [:memory/get track]
                              [:memory/query carto]
                              [:memory/search carto]]]
       (event-step/append! event-id step)))))

(defn interceptors-applied?
  "Check which memory interceptors are registered. For verification."
  []
  (let [has? (fn [event-id id]
               (boolean (some #(= id (:id %)) (ev/get-interceptors event-id))))]
    {:query-carto-filter?     (has? :memory/query :carto-filter)
     :search-carto-filter?    (has? :memory/search :carto-filter)
     :query-memory-tracking?  (has? :memory/query :memory-tracking)
     :search-memory-tracking? (has? :memory/search :memory-tracking)
     :get-memory-tracking?    (has? :memory/get :memory-tracking)}))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Interceptor
  [:map [:id :keyword] [:before {:optional true} ifn?] [:after {:optional true} ifn?]])

(m/=> drop-snippet-rows [:=> [:cat [:maybe :string] [:maybe [:int {:min 1}]]] [:maybe :string]])
(m/=> carto-filter-interceptor [:=> [:cat] Interceptor])
(m/=> memory-tracking-interceptor [:=> [:cat] Interceptor])
(m/=> register-interceptors! [:function
                              [:=> [:cat] :nil]
                              [:=> [:cat [:map [:carto-filter? ifn?] [:tracking? ifn?]]] :nil]])
(m/=> interceptors-applied?
      [:=> [:cat]
       [:map
        [:query-carto-filter? :boolean] [:search-carto-filter? :boolean]
        [:query-memory-tracking? :boolean] [:search-memory-tracking? :boolean]
        [:get-memory-tracking? :boolean]]])
