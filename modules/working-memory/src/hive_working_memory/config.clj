(ns hive-working-memory.config
  "Opening a working-memory store from configuration.

     (open-store {:backend :datalevin :path \"/abs/dir\"})  => store
     (close-store! store)                                  => nil

   The path is a DEDICATED directory for working memory, never a KG slot:
   the store must not become a second knowledge graph. Nothing is opened when
   this namespace loads; a store exists only once a caller asks for one, and
   that caller owns closing it.

   The backend is selected by config so a second adapter (NATS JetStream KV)
   can become the default later without touching callers. Unknown backends
   and a missing path are refused as data-carrying ex-info, naming keys, never
   values."
  (:require [clojure.string :as str]
            [hive-spi.working-memory.ports :as ports]
            [hive-working-memory.datalevin-store :as dl]))

(def backends
  "The backends this module can open."
  #{:datalevin})

(defn- refuse [message data]
  (throw (ports/refusal :wm/store-unavailable message data)))

(defn validate-config
  "CONFIG when it names a known backend and a non-blank path, else a refusal
   ex-info {:error :wm/store-unavailable :reason ...}. Pure."
  [{:keys [backend path] :as config}]
  (cond
    (not (map? config))
    (refuse "config must be a map" {:reason :not-a-map})

    (not (contains? backends backend))
    (refuse "unknown working-memory backend" {:reason :unknown-backend
                                              :backend backend
                                              :known backends})

    (or (not (string? path)) (str/blank? path))
    (refuse "working-memory :path must be a non-blank directory" {:reason :no-path})

    :else config))

(defn open-store
  "Open the IWorkingMemoryStore CONFIG names.

   CONFIG: {:backend :datalevin   ; required, one of `backends`
            :path    \"<dir>\"      ; required, a dedicated directory
            :opts    {...}}       ; optional, forwarded to the backend

   The directory is created when absent. Answers the store, which satisfies
   hive-spi.working-memory.ports/IWorkingMemoryStore and java.io.Closeable.
   Close it with `close-store!`."
  [config]
  (let [{:keys [backend path opts]} (validate-config config)]
    (case backend
      :datalevin (dl/open path opts))))

(defn close-store!
  "Close STORE as `open-store` answered it. Safe on nil and on a store already
   closed."
  [store]
  (when store (dl/close! store))
  nil)
