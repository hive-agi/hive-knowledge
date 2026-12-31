;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.role.tool
  "The `role` MCP tool: author and inspect RoleCards from MCP.

   Commands:
     list            {tags? project_id? limit?}         -> card summaries (read-only)
     get             {role}                             -> the full RoleCard (read-only)
     compose-preview {role | card, model?, task?, cwd?} -> the spawn-opts overlay
                      the composer would produce, context-bundle entries
                      reduced to a count (read-only)
     put             {card, i_mean_it}                  -> create or supersede a card
     create          {card}                             -> new id only
     update          {card}                             -> existing id only
     delete          {role, i_mean_it}                  -> retire an existing id

   `put` is a confirmed upsert; delete requires explicit boolean confirmation.
   Retirement appends a tombstone so older card revisions remain in history but
   cannot be retrieved or composed unless the id is explicitly recreated.

   Role ids arrive from MCP as strings ('reviewer' or 'role/reviewer'); every
   command resolves them through `composer/normalize-role-ref`, the same
   convention spawn uses, so a card authored here is the card a spawn finds.

   Stratified: `execute` is pure over injected ports ({:store IRoleStore
   :composer IRoleComposer}) and returns data; `tool-def` is the thin MCP
   edge. Neither names hive-mcp: the addon injects the live subsystem."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [hive-contracts.role.card :as card]
            [hive-contracts.role.ports :as rp]
            [hive-knowledge.role.composer :as composer]
            [hive-knowledge.role.store :as role-store]
            [malli.core :as m]))

(def verbs
  "`:multi/verb` entries for the role tool."
  [{:code "r?" :tool "role" :command "list"}
   {:code "r@" :tool "role" :command "get"}
   {:code "r~" :tool "role" :command "compose-preview"}
   {:code "r+" :tool "role" :command "put"}
   {:code "rc+" :tool "role" :command "create"}
   {:code "ru+" :tool "role" :command "update"}
   {:code "r-" :tool "role" :command "delete"}])

(def ^:private input-schemas
  {"list" [:map [:tags {:optional true} [:vector :string]]
            [:project_id {:optional true} :string]
            [:limit {:optional true} [:or :int :string]]]
   "get" [:map [:role {:optional true} [:or :string :keyword]]]
   "compose-preview" [:map [:role {:optional true} [:or :string :keyword]]
                      [:card {:optional true} :map]
                      [:model {:optional true} [:or :string :keyword]]
                      [:task {:optional true} :string]
                      [:cwd {:optional true} :string]]
   "put" [:map [:card :map] [:i_mean_it {:optional true} [:or :boolean :string]]]
   "create" [:map [:card :map]]
   "update" [:map [:card :map]]
   "delete" [:map [:role [:or :string :keyword]]
             [:i_mean_it {:optional true} [:or :boolean :string]]]})

(def ^:private summary-keys
  [:role/id :role/name :role/description :role/model :role/tags])

(defn- ok [data] {:ok? true :data data})

(defn- fail
  ([message] {:ok? false :error message})
  ([message extra] (merge {:ok? false :error message} extra)))

;;; ---------------------------------------------------------------------------
;;; JSON -> RoleCard coercion
;;; ---------------------------------------------------------------------------

(defn- qualify-key
  "Accept `id` as well as `role/id`: an unqualified key joins the role ns."
  [k]
  (let [k (keyword k)]
    (if (namespace k) k (keyword "role" (name k)))))

(defn- ->model
  "A model alias string becomes its keyword; any other string is a raw id."
  [m]
  (if (string? m)
    (let [k (keyword m)]
      (if (or (= k :inherit) (contains? card/model-alias-keys k)) k m))
    m))

(defn- ->tools
  "A string is a preset keyword; a map is an allow/deny spec."
  [t]
  (cond
    (string? t) (keyword t)
    (map? t)    (walk/keywordize-keys t)
    :else       t))

(defn- ->memory
  [m]
  (if (map? m)
    (let [m (walk/keywordize-keys m)]
      (cond-> m
        (sequential? (:types m)) (update :types #(mapv keyword %))))
    m))

(defn coerce-card
  "A RoleCard map from MCP-shaped JSON data: keys qualified into `role/`, the
   id normalised, model and tool specs turned into the keywords the schema
   wants. Returns the map unvalidated; `card/role-card` is the gate."
  [raw]
  (let [c (reduce-kv (fn [acc k v] (assoc acc (qualify-key k) v)) {} raw)]
    (cond-> c
      (contains? c :role/id)     (update :role/id #(if (string? %)
                                                     (composer/normalize-role-ref %)
                                                     %))
      (contains? c :role/model)  (update :role/model ->model)
      (contains? c :role/tools)  (update :role/tools ->tools)
      (contains? c :role/memory) (update :role/memory ->memory))))

(m/=> coerce-card [:=> [:cat :map] :map])

;;; ---------------------------------------------------------------------------
;;; Pure command core
;;; ---------------------------------------------------------------------------

(defn- blank-param? [x]
  (or (nil? x) (and (string? x) (str/blank? x))))

(defn- resolve-ref
  "The effective role-ref for a command: an inline `card` (coerced) wins,
   else the normalised `role` string. nil when neither is usable."
  [{:keys [role card]}]
  (cond
    (map? card)               (coerce-card card)
    (not (blank-param? role)) (composer/normalize-role-ref role)
    :else                     nil))

(defn- cmd-list [{:keys [store]} {:keys [tags project_id limit]}]
  (let [q     (cond-> {}
                (seq tags)    (assoc :tags (vec tags))
                project_id    (assoc :project-id project_id)
                (some? limit) (assoc :limit (if (string? limit) (parse-long limit) limit)))
        cards (rp/list-roles store q)]
    (ok {:count (count cards)
         :roles (mapv #(select-keys % summary-keys) cards)})))

(defn- cmd-get [{:keys [store]} params]
  (let [ref (resolve-ref (dissoc params :card))]
    (if (nil? ref)
      (fail "get needs a valid `role` id (e.g. reviewer)")
      (if-let [c (rp/get-role store ref)]
        (ok {:role c})
        (fail (str "role not found: " (:role params)) {:not-found? true})))))

(defn- trim-overlay
  "The overlay without the bundle's entries (they can be large), keeping the
   rendered text and how many entries fed it."
  [overlay]
  (cond-> overlay
    (:context-bundle overlay)
    (update :context-bundle
            (fn [b] (-> (dissoc b :entries)
                        (assoc :entry-count (count (:entries b))))))))

(defn- cmd-compose-preview [{:keys [store composer]} {:keys [model task cwd] :as params}]
  (let [ref (resolve-ref params)]
    (cond
      (nil? ref)
      (fail "compose-preview needs a `role` id or an inline `card`")

      (and (not (map? ref)) (nil? (rp/get-role store ref)))
      (fail (str "role not found: " (:role params)) {:not-found? true})

      :else
      (let [step (cond-> {} (some? model) (assoc :model (->model model)))
            ctx  (cond-> {} task (assoc :task task) cwd (assoc :cwd cwd))]
        (ok {:overlay (trim-overlay (rp/compose composer ref step ctx))})))))

(defn- cmd-put [{:keys [store]} {:keys [card i_mean_it]}]
  (cond
    (not (map? card))
    (fail "put needs a `card` object")

    (not (true? i_mean_it))
    (fail (str "put supersedes the active card for its id; nothing was stored. "
               "Repeat with i_mean_it=true to confirm.")
          {:confirmation-required? true})

    :else
    (try
      (ok (rp/put-role! store (card/role-card (coerce-card card))))
      (catch clojure.lang.ExceptionInfo e
        (if (= :role/invalid (:error (ex-data e)))
          (fail "not a valid RoleCard"
                {:explanation (let [s (pr-str (:explanation (ex-data e)))]
                                (subs s 0 (min 400 (count s))))})
          (fail (or (ex-message e) "put failed")))))))

(defn- cmd-write [{:keys [store]} command {:keys [card]}]
  (let [c (card/role-card (coerce-card card))
        id (:role/id c)
        existing (rp/get-role store id)]
    (cond
      (and (= command "create") existing)
      (fail (str "role already exists: " id) {:already-exists? true})
      (and (= command "update") (nil? existing))
      (fail (str "role not found: " id) {:not-found? true})
      :else (ok (rp/put-role! store c)))))

(defn- cmd-delete [{:keys [store]} {:keys [role i_mean_it]}]
  (let [id (composer/normalize-role-ref role)]
    (cond
      (not (true? i_mean_it))
      (fail "delete is destructive; repeat with i_mean_it=true to confirm; nothing removed"
            {:confirmation-required? true})
      (not (satisfies? role-store/IRoleRetirement store))
      (fail "role store does not support retirement; nothing removed")
      :else
      (if-let [existing (rp/get-role store id)]
        (ok {:removed (select-keys existing summary-keys)
             :retirement (role-store/retire-role! store id)})
        (fail (str "role not found: " role "; nothing removed") {:not-found? true})))))

(defn execute
  "Run one schema-validated role command over injected ports. Errors are data."
  [ports command params]
  (try
    (let [command (some-> command name str/lower-case)
          schema (get input-schemas command)]
      (cond
        (nil? schema) (fail (str "unknown role command: " command))
        (not (m/validate schema params))
        (fail (str "invalid " command " input")
              {:explanation (let [s (pr-str (m/explain schema params))]
                              (subs s 0 (min 400 (count s))))})
        :else
        (case command
          "list" (cmd-list ports params)
          "get" (cmd-get ports params)
          "compose-preview" (cmd-compose-preview ports params)
          "put" (cmd-put ports params)
          "create" (cmd-write ports command params)
          "update" (cmd-write ports command params)
          "delete" (cmd-delete ports params))))
    (catch Throwable t
      (fail (or (ex-message t) (str t))))))

(m/=> execute [:=> [:cat [:map [:store [:fn #(satisfies? rp/IRoleStore %)]]]
                    [:maybe [:or :string :keyword]] :map]
               [:map [:ok? :boolean]]])

;;; ---------------------------------------------------------------------------
;;; MCP edge
;;; ---------------------------------------------------------------------------

(defn- reply [result]
  (cond-> {:content [{:type "text" :text (json/generate-string result)}]}
    (not (:ok? result)) (assoc :isError true)))

(defn handler
  "The `role` tool handler over `subsystem`, a no-arg fn returning the live
   {:store :composer ...} map or nil. Shared by the MCP tool and the
   `:multi/tool` hook so both reach the same code."
  [subsystem]
  (fn [params]
    (let [params (or params {})
          c      (or (get params "card") (:card params))
          p      (cond-> (walk/keywordize-keys (dissoc params "card" :card))
                   c (assoc :card c))]
      (reply
       (if-let [ports (subsystem)]
         (execute ports (:command p) (dissoc p :command))
         (fail "role subsystem is not initialized"))))))

(defn tool-def
  "The role tool over the injected live subsystem."
  [{:keys [subsystem]}]
  {:name "role"
   :description (str "RoleCards: list/get/compose-preview, create (new id only), "
                     "update (existing id only), put (confirmed upsert), "
                     "delete (confirmed retirement). Delete returns the removed card summary.")
   :inputSchema {:type "object"
                 :properties {"command" {:type "string"
                                          :enum ["list" "get" "compose-preview" "put" "create" "update" "delete"]}
                              "role" {:type "string" :description "[get|delete|compose-preview] RoleCard id."}
                              "card" {:type "object" :description "[create|update|put] RoleCard as JSON; [compose-preview] inline draft."}
                              "i_mean_it" {:type "boolean" :description "[put|delete] Required true to confirm."}
                              "tags" {:type "array" :items {:type "string"}}
                              "project_id" {:type "string"}
                              "limit" {:type "integer"}
                              "model" {:type "string"}
                              "task" {:type "string"}
                              "cwd" {:type "string"}}
                 :required ["command"]}
   :handler (handler subsystem)})
