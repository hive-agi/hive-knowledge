;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.vector.metadata-store
  "Datahike-backed metadata DB for memory entries.

   Companion to the Proximum vector index — stores structured fields
   (type, tags, content, staleness, etc.) in Datahike with full Datalog
   query support and time-travel history.

   Follows the done_archive/store.clj singleton pattern:
   - Lazy initialization via ensure-conn!
   - File-backed persistence at data/vector/metadata/
   - In-memory option for testing

   Store path: data/vector/metadata/
   Separate from KG store (different lifecycle, different data domain)."
  (:require [datahike.api :as d]
            [hive-dsl.result :refer [rescue]]
            [clojure.java.io :as io]
            [taoensso.timbre :as log]
            [malli.core :as m]
            [hive-knowledge.vector.schema :as vs]))

;; =============================================================================
;; Schema
;; =============================================================================

(def mem-entry-schema
  "Schema for memory entry metadata.
   Datahike :schema-flexibility :read — only :db/unique and :db.cardinality/many
   need explicit schema. Other attrs are schemaless."
  {:mem-entry/id              {:db/unique :db.unique/identity
                               :db/doc "Unique entry ID (timestamped string)"}
   :mem-entry/type            {:db/doc "Entry type keyword (note, axiom, decision, etc.)"}
   :mem-entry/tags            {:db/cardinality :db.cardinality/many
                               :db/doc "Set of classification tags"}
   :mem-entry/content         {:db/doc "Entry content (string or serialized JSON)"}
   :mem-entry/content-hash    {:db/doc "SHA-256 of normalized content for dedup"}
   :mem-entry/created         {:db/doc "ISO 8601 creation timestamp"}
   :mem-entry/updated         {:db/doc "ISO 8601 last update timestamp"}
   :mem-entry/duration        {:db/doc "Duration category: ephemeral, short, medium, long, permanent"}
   :mem-entry/expires         {:db/doc "ISO 8601 expiration timestamp (empty = no expiry)"}
   :mem-entry/project-id      {:db/doc "Project scope identifier"}
   :mem-entry/access-count    {:db/doc "Number of times accessed"}
   :mem-entry/helpful-count   {:db/doc "Number of helpful feedback events"}
   :mem-entry/unhelpful-count {:db/doc "Number of unhelpful feedback events"}
   :mem-entry/staleness-alpha {:db/doc "Beta distribution alpha (staleness)"}
   :mem-entry/staleness-beta  {:db/doc "Beta distribution beta (staleness)"}
   :mem-entry/staleness-source {:db/doc "Source of staleness propagation"}
   :mem-entry/staleness-depth {:db/doc "Staleness propagation depth"}
   :mem-entry/agent-id        {:db/doc "Agent that created the entry"}
   :mem-entry/abstraction-level {:db/doc "Abstraction level 1-4"}
   :mem-entry/kg-outgoing     {:db/cardinality :db.cardinality/many
                               :db/doc "Outgoing KG edge IDs"}
   :mem-entry/kg-incoming     {:db/cardinality :db.cardinality/many
                               :db/doc "Incoming KG edge IDs"}
   :mem-entry/source-hash     {:db/doc "Hash of source file (for grounding)"}
   :mem-entry/source-file     {:db/doc "Source file path (for grounding)"}
   :mem-entry/grounded-at     {:db/doc "Timestamp of last grounding check"}
   :mem-entry/grounded-from   {:db/doc "Source of grounding data"}
   :mem-entry/knowledge-gaps  {:db/cardinality :db.cardinality/many
                               :db/doc "Identified knowledge gaps"}})

(defn datahike-schema
  "Returns the Datahike-compatible schema as transaction data."
  []
  (vec (for [[attr props] mem-entry-schema]
         (merge {:db/ident attr} props))))

(m/=> datahike-schema [:=> [:cat] [:vector [:map [:db/ident :keyword]]]])

;; =============================================================================
;; Connection State
;; =============================================================================

(defonce ^:private conn-atom (atom nil))
(def ^:private default-db-path "data/vector/metadata")
(defonce ^:private db-path-atom (atom default-db-path))

;; =============================================================================
;; Configuration
;; =============================================================================

(defn- make-config
  "Create Datahike config for metadata store."
  [db-path]
  (let [store-id (java.util.UUID/nameUUIDFromBytes
                  (.getBytes "hive-proximum-metadata"))]
    {:store {:backend :file
             :path db-path
             :id store-id}
     :schema-flexibility :read
     :keep-history? true
     :index :datahike.index/persistent-set}))

;; =============================================================================
;; Path Management
;; =============================================================================

(defn set-db-path!
  "Override the database path. Must be called before first ensure-conn!.
   Accepts a string path (file backend) or a Datahike config map."
  [path-or-config]
  (when @conn-atom
    (throw (ex-info "Cannot change db-path after connection is open"
                    {:current-path @db-path-atom :requested path-or-config})))
  (reset! db-path-atom path-or-config))

(def ^:private PathOrConfig
  "A file-backend path string, or a whole Datahike config map."
  [:or :string :map])

(m/=> set-db-path! [:=> [:cat PathOrConfig] PathOrConfig])

(defn- resolve-config
  "Resolve current config — supports string paths and config maps."
  []
  (let [v @db-path-atom]
    (if (map? v) v (make-config v))))

(defn- validate-file-path!
  "Ensure database directory exists (file backend only)."
  [cfg]
  (when (= :file (get-in cfg [:store :backend]))
    (let [db-path (get-in cfg [:store :path])]
      (when (or (nil? db-path) (= "" db-path))
        (throw (ex-info "Datahike file backend requires :store :path"
                        {:cfg cfg})))
      (let [dir (io/file db-path)]
        (when-not (.exists dir)
          (log/info "Creating metadata store directory" {:path db-path})
          (.mkdirs dir)))))
  cfg)

;; =============================================================================
;; Connection Lifecycle
;; =============================================================================

(defn ensure-conn!
  "Ensure the Datahike metadata connection is initialized. Lazy, idempotent.
   Returns the connection."
  []
  (when (nil? @conn-atom)
    (let [cfg (resolve-config)]
      (log/info "Initializing metadata Datahike store" {:cfg cfg})
      (validate-file-path! cfg)
      (let [schema-tx (datahike-schema)
            new-db? (not (d/database-exists? cfg))]
        (when new-db?
          ;; Clean up empty directory (Datahike requirement)
          (when (= :file (get-in cfg [:store :backend]))
            (let [dir (io/file (get-in cfg [:store :path]))]
              (when (and (.exists dir) (.isDirectory dir)
                         (empty? (.listFiles dir)))
                (.delete dir))))
          (log/info "Creating new metadata database" {:cfg cfg})
          (d/create-database cfg))
        (let [conn (d/connect cfg)]
          (when new-db?
            (log/info "Transacting metadata schema" {:attributes (count schema-tx)})
            (d/transact conn schema-tx))
          (reset! conn-atom conn)))))
  @conn-atom)

(m/=> ensure-conn! [:=> [:cat] vs/Conn])

(defn close!
  "Close the Datahike connection and release resources."
  []
  (when-let [c @conn-atom]
    (log/info "Closing metadata Datahike store" {:path @db-path-atom})
    (try
      (d/release c)
      (catch Exception e
        (log/warn "Failed to release metadata connection"
                  {:error (.getMessage e)})))
    (reset! conn-atom nil)))

(m/=> close! [:=> [:cat] :nil])

(defn reset-store!
  "NON-DESTRUCTIVE — close current conn and reopen against the SAME on-disk DB.

   Renamed semantics 2026-04-28 — see AXIOM 'Never NUKE Data — Destruction
   Requires Explicit, Loud, Guarded Consent'. Prior impl called
   (d/delete-database cfg), which silently wiped the live metadata store
   when invoked via test fixtures running in the same JVM as the coordinator.
   Destructive wipe lives on delete-database! with :i-mean-it confirm."
  []
  (log/info "Reopening metadata store (non-destructive)" {:path @db-path-atom})
  (when-let [c @conn-atom]
    (rescue nil
      (d/release c)))
  (reset! conn-atom nil)
  (ensure-conn!))

(m/=> reset-store! [:=> [:cat] vs/Conn])

(defn delete-database!
  "DESTRUCTIVE — delete the metadata-store database from disk. Requires
   `confirm` to be `:i-mean-it`; any other value throws.

   See AXIOM 'Never NUKE Data — Destruction Requires Explicit, Loud,
   Guarded Consent'. Emits high-severity telemetry events before and after
   deletion so an unintended wipe is forensically traceable.

   Test code that needs a fresh persistent metadata store MUST point
   @db-path-atom at a temp directory (via set-db-path!) before invoking
   this — never the production data path."
  [confirm]
  (when-not (= confirm :i-mean-it)
    (throw (ex-info "delete-database! requires confirm=:i-mean-it"
                    {:passed-confirm confirm
                     :hint "This call deletes the metadata-store database from disk. Pass :i-mean-it explicitly to proceed."
                     :backend :datahike
                     :db-path @db-path-atom})))
  (log/error "[storage/destruction-fired] metadata-store delete-database! invoked"
             {:backend :datahike
              :db-path @db-path-atom
              :stacktrace (mapv str (.getStackTrace (Throwable.)))})
  (when-let [c @conn-atom]
    (rescue nil
      (d/release c)))
  (let [cfg (resolve-config)]
    (when (d/database-exists? cfg)
      (d/delete-database cfg)))
  (reset! conn-atom nil)
  (log/error "[storage/destruction-completed] metadata-store database deleted"
             {:backend :datahike :db-path @db-path-atom})
  nil)

(m/=> delete-database! [:=> [:cat [:or :keyword :string :nil :boolean]] :nil])

;; =============================================================================
;; Batch Transaction Support
;; =============================================================================

(def ^:dynamic *batch-tx*
  "When bound to an atom, transact! accumulates tx-data instead of writing.
   Flushed as single transaction by run-batched."
  nil)

;; =============================================================================
;; Data Operations
;; =============================================================================

(defn transact!
  "Transact data into the metadata store.
   When inside run-batched, accumulates into batch for single flush."
  [tx-data]
  (if *batch-tx*
    (swap! *batch-tx* into tx-data)
    (d/transact (ensure-conn!) tx-data)))

(m/=> transact! [:=> [:cat vs/TxData] [:or vs/TxReport [:vector :any]]])

(defn run-batched
  "Execute f with all transact! calls accumulated into a single transaction.
   Returns f's result. Flushes the batch after f completes.
   Per Datahike creator: 100k datoms in one tx takes seconds vs minutes individually."
  [f]
  (let [batch (atom [])]
    (binding [*batch-tx* batch]
      (let [result (f)
            all-tx @batch]
        (when (seq all-tx)
          (d/transact (ensure-conn!) all-tx))
        result))))

(m/=> run-batched [:=> [:cat [:=> [:cat] :any]] :any])

(defn query
  "Execute a Datalog query against current DB snapshot."
  ([q]
   (d/q q (d/db (ensure-conn!))))
  ([q & inputs]
   (apply d/q q (d/db (ensure-conn!)) inputs)))

(m/=> query [:=> [:cat [:or [:vector :any] :map] [:* :any]] :any])

(defn pull-entity
  "Pull an entity with a pull pattern."
  [pattern eid]
  (d/pull (d/db (ensure-conn!)) pattern eid))

(m/=> pull-entity [:=> [:cat [:vector :any] [:or :int [:vector :any] :keyword]] [:maybe :map]])

(defn db-snapshot
  "Get the current database snapshot value."
  []
  (d/db (ensure-conn!)))

(m/=> db-snapshot [:=> [:cat] vs/Db])

;; =============================================================================
;; Temporal Queries
;; =============================================================================

(defn history-db
  "Full history database for temporal queries."
  []
  (d/history (d/db (ensure-conn!))))

(m/=> history-db [:=> [:cat] vs/Db])

(defn as-of-db
  "Database as of a specific transaction or timestamp."
  [tx-or-time]
  (d/as-of (d/db (ensure-conn!)) tx-or-time))

(m/=> as-of-db [:=> [:cat [:or :int inst?]] vs/Db])

;; =============================================================================
;; Domain Queries
;; =============================================================================

(defn get-entry-by-id
  "Pull a full memory entry by its ID string.
   Returns nil if the entry does not exist.
   Uses rescue — Datahike throws :entity-id/missing on absent lookup-refs."
  [id]
  (let [result (rescue nil (pull-entity '[*] [:mem-entry/id id]))]
    (when (:mem-entry/id result) result)))

(m/=> get-entry-by-id [:=> [:cat [:maybe vs/EntryId]] [:maybe [:map [:mem-entry/id vs/EntryId]]]])

(defn find-by-content-hash
  "Find entries matching a content hash. Returns seq of IDs."
  [content-hash]
  (query '[:find [?id ...]
           :in $ ?hash
           :where
           [?e :mem-entry/content-hash ?hash]
           [?e :mem-entry/id ?id]]
         content-hash))

(m/=> find-by-content-hash [:=> [:cat :string] [:sequential vs/EntryId]])

(defn find-by-type
  "Find entry IDs by type."
  [entry-type & [{:keys [project-id]}]]
  (let [type-str (if (keyword? entry-type) (name entry-type) (str entry-type))]
    (if project-id
      (query '[:find [?id ...]
               :in $ ?type ?pid
               :where
               [?e :mem-entry/type ?type]
               [?e :mem-entry/project-id ?pid]
               [?e :mem-entry/id ?id]]
             type-str project-id)
      (query '[:find [?id ...]
               :in $ ?type
               :where
               [?e :mem-entry/type ?type]
               [?e :mem-entry/id ?id]]
             type-str))))

(def ^:private EntryType
  "An entry type, as a keyword (its name is stored) or a string."
  [:or :keyword :string])

(def ^:private ProjectOpts
  "Optional project filter."
  [:maybe [:map [:project-id {:optional true} [:maybe :string]]]])

(m/=> find-by-type [:=> [:cat EntryType [:? ProjectOpts]] [:sequential vs/EntryId]])

(defn find-by-tags
  "Find entry IDs that have ALL specified tags."
  [tags & [{:keys [project-id]}]]
  (if (empty? tags)
    []
    (let [;; Build dynamic query with one clause per tag
          base-where '[[?e :mem-entry/id ?id]]
          tag-clauses (mapv (fn [tag] ['?e :mem-entry/tags tag]) tags)
          project-clause (when project-id
                           [['?e :mem-entry/project-id project-id]])
          where-clauses (vec (concat base-where tag-clauses project-clause))]
      (d/q {:find '[[?id ...]]
            :where where-clauses}
           (d/db (ensure-conn!))))))

(m/=> find-by-tags [:=> [:cat [:or [:sequential :string] [:set :string]] [:? ProjectOpts]] [:sequential vs/EntryId]])

(defn find-expired
  "Find IDs of entries whose :mem-entry/expires is in the past."
  []
  (let [_now (str (java.time.ZonedDateTime/now (java.time.ZoneId/systemDefault)))
        all-with-expires (query '[:find ?id ?expires
                                  :where
                                  [?e :mem-entry/id ?id]
                                  [?e :mem-entry/expires ?expires]])]
    (->> all-with-expires
         (filter (fn [[_id expires]]
                   (and (string? expires)
                        (seq expires)
                        (rescue false
                          (let [exp (java.time.ZonedDateTime/parse expires)]
                                                      (.isBefore exp (java.time.ZonedDateTime/now
                                                                      (java.time.ZoneId/systemDefault))))))))
         (mapv first))))

(m/=> find-expired [:=> [:cat] [:vector vs/EntryId]])

(defn find-expiring-soon
  "Find IDs of entries expiring within N days."
  [days]
  (let [now (java.time.ZonedDateTime/now (java.time.ZoneId/systemDefault))
        deadline (.plusDays now days)
        all-with-expires (query '[:find ?id ?expires
                                  :where
                                  [?e :mem-entry/id ?id]
                                  [?e :mem-entry/expires ?expires]])]
    (->> all-with-expires
         (filter (fn [[_id expires]]
                   (and (string? expires)
                        (seq expires)
                        (rescue false
                          (let [exp (java.time.ZonedDateTime/parse expires)]
                                                      (and (.isAfter exp now)
                                                           (.isBefore exp deadline)))))))
         (mapv first))))

(m/=> find-expiring-soon [:=> [:cat :int] [:vector vs/EntryId]])

(defn count-entries
  "Count total entries, optionally filtered by type."
  [& [entry-type]]
  (if entry-type
    (let [type-str (if (keyword? entry-type) (name entry-type) (str entry-type))]
      (or (first (first (query '[:find (count ?e)
                                 :in $ ?type
                                 :where
                                 [?e :mem-entry/type ?type]]
                               type-str)))
          0))
    (or (first (first (query '[:find (count ?e)
                               :where
                               [?e :mem-entry/id _]])))
        0)))

(m/=> count-entries [:=> [:cat [:? [:maybe EntryType]]] [:int {:min 0}]])

(defn all-entry-ids
  "Return all entry IDs."
  []
  (query '[:find [?id ...]
           :where [?e :mem-entry/id ?id]]))

(m/=> all-entry-ids [:=> [:cat] [:sequential vs/EntryId]])

;; =============================================================================
;; Test Support
;; =============================================================================

(defn reset-for-test!
  "Tear down connection and reset path. Test fixtures only."
  []
  (close!)
  (reset! conn-atom nil)
  (reset! db-path-atom default-db-path))

(m/=> reset-for-test! [:=> [:cat] :string])