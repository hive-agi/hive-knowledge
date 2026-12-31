(ns hive-knowledge.test-support.mem-store
  "In-memory store stub for the done-archive and metadata-store tests.

   NO-VENDOR-IN-TESTS (kanban 20260728115103-222a54fc): this is the ONE test
   ns that names the storage engine. done-archive and metadata-store are
   themselves the engine's adapters, so their tests still need a real
   in-memory store, but they reach it only through this surface and treat
   the connection as opaque. Like adapter-owned tests, this stub stays out
   of the inventory.

   Surface: mem-config, open!, create!, connect, release!, destroy!,
   ensure-norms!, transact!, q, pull, schema, connection?, db?."
  (:require [clojure.java.io :as io]
            [datahike.api :as d]
            [datahike.connector :as dc]
            [datahike.db.utils :as dbu]
            [datahike.norm.norm :as norm]))

(defn mem-config
  "A fresh in-memory store config (random store id, read-time schema).
   `overrides` is merged on top, e.g. {:keep-history? true}."
  ([] (mem-config {}))
  ([overrides]
   (merge {:store {:backend :memory
                   :id (random-uuid)}
           :schema-flexibility :read
           :index :datahike.index/persistent-set}
          overrides)))

(defn create!
  "Create the database `cfg` describes."
  [cfg]
  (d/create-database cfg))

(defn connect
  "Connect to an existing database."
  [cfg]
  (d/connect cfg))

(defn open!
  "Create and connect. With no cfg, a fresh in-memory store."
  ([] (open! (mem-config)))
  ([cfg]
   (create! cfg)
   (connect cfg)))

(defn release!
  "Release a connection, keeping its database."
  [conn]
  (d/release conn))

(defn destroy!
  "Release a connection and delete its database."
  [conn]
  (let [cfg (:config @conn)]
    (d/release conn)
    (when (d/database-exists? cfg)
      (d/delete-database cfg))))

(defn ensure-norms!
  "Apply the norms under classpath resource `resource-path`, idempotently."
  [conn resource-path]
  (norm/ensure-norms! conn (io/resource resource-path)))

(defn transact!
  "Transact `tx` (tx-data vector or {:tx-data ...}) on `conn`."
  [conn tx]
  (d/transact conn tx))

(defn q
  "Run datalog `query` against the current value of `conn`."
  [query conn & inputs]
  (apply d/q query (d/db conn) inputs))

(defn pull
  "Pull `eid` with `pattern` from the current value of `conn`."
  [conn pattern eid]
  (d/pull (d/db conn) pattern eid))

(defn schema
  "The schema map of the current value of `conn`."
  [conn]
  (d/schema (d/db conn)))

(defn connection?
  "Is `x` a store connection?"
  [x]
  (dc/connection? x))

(defn db?
  "Is `x` a store database value (current, history or as-of)?"
  [x]
  (dbu/db? x))
