(ns hive-knowledge.role.store
  "MemoryRoleStore — the `IRoleStore` concretion backed by the `:role`
   MEMORY type.

   SERIALIZATION. A RoleCard is persisted as exactly ONE memory entry:
     :type    \"role\"
     :content (pr-str role-card)            ; the card as EDN text
     :tags    [\"role\" \"role:<id-name>\"  ; lookup anchors
               & (:role/tags card)]         ; free tags for list-roles
   `<id-name>` is `(name (:role/id card))`, so `:role/reviewer` anchors on
   the tag `role:reviewer`. The card itself is the source of truth — the
   memory envelope only carries the addressing tags and scope. Supersession
   is append-only: each write adds an entry; reads pick the NEWEST entry
   (by :created, :id tiebreak) per id. A retirement appends a tombstone;
   reads collapse revisions before free-tag filtering to prevent resurrection.

   READ/WRITE PATH. Writes and reads go through the canonical memory CRUD
   surface (KG edges, dedup, scope injection, read-after-write consistency come
   for free). The MCP JSON envelope is parsed back to data and the `:content`
   EDN back into a card, gating every result through `hive-contracts.role.card/valid?`
   so a malformed or stale entry surfaces as a miss (nil), never a bad card.
   Reads request full verbosity and all-scope; project filtering, when asked, is
   applied here on the entry's :project-id.

   The `:role` type needs no prior registration: the memory type-registry is
   permissive for safe tokens, so writes auto-register it.

   Loadable leaf: the memory-CRUD namespaces are reached via `requiring-resolve`
   at call time; only the pure SPI leaves (`hive-contracts.role.ports` /
   `hive-contracts.role.card`) and stock `clojure.data.json` / `clojure.edn` are
   required directly. Wraps a `defrecord` so the impl is plain data."
  (:require [hive-contracts.role.card :as card]
            [hive-contracts.role.ports :as rp]
            [clojure.data.json :as json]
            [clojure.edn :as edn]
            [malli.core :as m]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ^:private ^:const role-type
  "Memory `:type` token under which RoleCards are persisted."
  "role")

(defprotocol IRoleRetirement
  "Retire a RoleCard id by appending a tombstone; reads must hide it."
  (retire-role! [this role-id]))

(def ^:private ^:const get-role-fetch-limit
  "How many `role:<id>` entries to pull when resolving one id; ample headroom
   over the expected handful of supersessions, then NEWEST is chosen."
  50)

(def ^:private ^:const default-list-limit
  "Default fetch ceiling for `list-roles` when the query names no :limit."
  100)

(defn- handle-add*
  "Lazily resolve + invoke memory `handle-add` (keeps this ns a leaf)."
  [args]
  ((requiring-resolve 'hive-mcp.tools.memory.crud.write/handle-add) args))

(defn- handle-query*
  "Lazily resolve + invoke memory `handle-query` (keeps this ns a leaf)."
  [args]
  ((requiring-resolve 'hive-mcp.tools.memory.crud.query/handle-query) args))

(defn- response-error?
  "True when an MCP response is an error envelope."
  [resp]
  (boolean (:isError resp)))

(defn- role-tag
  "The lookup-anchor tag for a role id keyword: \"role:<id-name>\"."
  [role-ref]
  (str "role:" (name role-ref)))

(defn- query-roles*
  "Query full role entries. An injected :query is useful for isolated tests."
  [opts extra]
  (let [base (merge {:type role-type :verbosity "full" :scope "all"} extra)
        args (cond-> base
               (:directory opts) (assoc :directory (:directory opts)))]
    (try
      ((or (:query opts) handle-query*) args)
      (catch Throwable t
        {:isError true :text (str "role query failed: " (.getMessage t))}))))

(defn- parse-query-entries
  "Parse a `handle-query` MCP response into a vector of entry maps (keyword
   keys). Returns [] on an error envelope or unparseable text — a read miss
   is an empty list, never an exception."
  [resp]
  (if (response-error? resp)
    []
    (try
      (let [parsed (json/read-str (or (:text resp) "[]") :key-fn keyword)]
        (if (sequential? parsed) (vec parsed) []))
      (catch Exception _ []))))

(defn- entry->revision
  "A tombstone must remain distinguishable from malformed entries."
  [entry]
  (try
    (let [value (edn/read-string (:content entry))]
      (cond
        (and (map? value) (= true (:role/deleted? value))
             (keyword? (:role/id value))) {:deleted-id (:role/id value)}
        (card/valid? value) {:card value}
        :else nil))
    (catch Exception _ nil)))

(defn- newest-first
  "Order entries newest-first by [:created :id] descending. Both fields are
   time-encoded (id is a `<ts>-<hash>` token), so either alone disambiguates."
  [entries]
  (sort-by (fn [e] [(str (:created e)) (str (:id e))])
           (fn [a b] (compare b a))
           entries))

(defn- distinct-by
  "Lazily keep the FIRST element per `(f x)`. Over a newest-first seq this
   collapses supersessions to the latest revision of each role id."
  [f coll]
  (let [seen (volatile! #{})]
    (filter (fn [x]
              (let [k (f x)]
                (when-not (contains? @seen k)
                  (vswap! seen conj k)
                  true)))
            coll)))

(defrecord MemoryRoleStore [opts]
  rp/IRoleStore
  (get-role [_ role-ref]
    (cond
      (map? role-ref) (when (card/valid? role-ref) role-ref)
      (keyword? role-ref)
      (let [resp (query-roles* opts {:tags [(role-tag role-ref)]
                                     :limit get-role-fetch-limit})
            revision (->> (parse-query-entries resp)
                          newest-first
                          (keep entry->revision)
                          (some #(when (= role-ref (or (:deleted-id %) (get-in % [:card :role/id]))) %)))]
        (:card revision))
      :else nil))
  (list-roles [_ query]
    (let [{:keys [tags project-id limit]} query
          q-limit (if limit (max (* 4 limit) default-list-limit) default-list-limit)
          ;; Filter tags AFTER tombstone collapse. Pre-filtering hides a tombstone
          ;; that lacks an older revision's free tags and resurrects the role.
          resp (query-roles* opts {:tags [] :limit q-limit})
          entries (cond->> (parse-query-entries resp)
                    project-id (filter #(= project-id (:project-id %))))
          cards (->> entries newest-first
                     (keep entry->revision)
                     (distinct-by #(or (:deleted-id %) (get-in % [:card :role/id])))
                     (keep :card)
                     (filter #(every? (set (:role/tags %)) tags)))]
      (vec (cond->> cards limit (take limit)))))
  (put-role! [_ role-card]
    (let [c (card/role-card role-card)
          id (:role/id c)
          tags (into ["role" (role-tag id)] (:role/tags c))
          resp ((or (:add opts) handle-add*)
                (cond-> {:type role-type :content (pr-str c) :tags tags}
                  (:directory opts) (assoc :directory (:directory opts))))]
      (when (response-error? resp)
        (throw (ex-info (str "RoleCard store write failed: " (:text resp))
                        {:error :role/store-failed :role/id id :response resp})))
      {:stored? true :role/id id :revision 1}))
  IRoleRetirement
  (retire-role! [_ role-id]
    (let [resp ((or (:add opts) handle-add*)
                (cond-> {:type role-type
                         :content (pr-str {:role/id role-id :role/deleted? true})
                         :tags ["role" (role-tag role-id)]}
                  (:directory opts) (assoc :directory (:directory opts))))]
      (when (response-error? resp)
        (throw (ex-info (str "RoleCard retirement failed: " (:text resp))
                        {:error :role/store-failed :role/id role-id :response resp})))
      {:removed? true :role/id role-id})))

(defn make-memory-role-store
  "Construct a MemoryRoleStore over :role memory entries. With no opts,
   the canonical memory handlers are used. :directory scopes those handlers;
   :query and :add may inject memory-handler fns for isolated port tests."
  ([] (make-memory-role-store {}))
  ([opts] (->MemoryRoleStore (or opts {}))))

(m/=> make-memory-role-store [:function
                               [:=> [:cat] [:fn #(satisfies? rp/IRoleStore %)]]
                               [:=> [:cat [:maybe :map]] [:fn #(satisfies? rp/IRoleStore %)]]])
