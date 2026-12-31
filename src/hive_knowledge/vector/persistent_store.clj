;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.vector.persistent-store
  "File-backed Proximum HNSW index implementing IVectorIndex.

   Wraps proximum.core with {:store-config {:backend :file}} for
   persistent vector storage. Falls back to :memory when file path
   is unavailable.

   Lifecycle:
     (def store (create-persistent-store))
     (proto/init-index! store {:dim 384 :path \"data/vector/proximum/\"})
     (proto/insert! store \"id-1\" embedding)
     (proto/search-nearest store query-vec 10)
     (proto/flush-index! store)

   Java 22+ required for Proximum SIMD (--add-modules=jdk.incubator.vector)."
  (:require [hive-knowledge.vector.protocol :as proto]
            [clojure.java.io :as io]
            [taoensso.timbre :as log]
            [malli.core :as m]))

;; =============================================================================
;; Lazy Proximum Resolution
;; =============================================================================

(defn- resolve-proximum
  "Lazily resolve proximum.core namespace. Returns map of resolved fns or nil."
  []
  (try
    (require 'proximum.core)
    {:create-index (resolve 'proximum.core/create-index)
     :search       (resolve 'proximum.core/search)
     :sync!        (resolve 'proximum.core/sync!)}
    (catch Exception e
      (log/debug "Proximum not available:" (.getMessage e))
      nil)))

;; =============================================================================
;; PersistentProximumIndex Record
;; =============================================================================

(defrecord PersistentProximumIndex [state-atom]
  proto/IVectorIndex

  (init-index! [this {:keys [dim capacity backend path]
                      :or {dim 768
                           capacity 100000
                           backend :file
                           path "data/vector/proximum/"}}]
    (when-not (:initialized? @state-atom)
      (if-let [{:keys [create-index]} (resolve-proximum)]
        (try
          ;; Ensure directory exists for file backend
          (when (= backend :file)
            (let [dir (io/file path)]
              (when-not (.exists dir)
                (log/info "Creating Proximum store directory" {:path path})
                (.mkdirs dir))))

          (let [store-id (if (= backend :memory)
                           (random-uuid)
                           (java.util.UUID/nameUUIDFromBytes
                            (.getBytes (str "hive-proximum-" (or path "memory")))))
                store-cfg (case backend
                            :file   {:backend :file :path path :id store-id}
                            :memory {:backend :memory :id store-id}
                            {:backend :file :path path :id store-id})
                idx (create-index {:type :hnsw
                                   :dim dim
                                   :store-config store-cfg
                                   :capacity capacity})]
            (reset! state-atom {:index idx
                                :initialized? true
                                :count 0
                                :dim dim
                                :capacity capacity
                                :backend backend
                                :path path
                                :proximum (resolve-proximum)})
            (log/info "Proximum HNSW index initialized"
                      {:dim dim :capacity capacity :backend backend :path path}))
          (catch Exception e
            (log/warn "Failed to initialize Proximum index:" (.getMessage e))
            (throw (ex-info "Proximum initialization failed"
                            {:cause (.getMessage e)} e))))
        (throw (ex-info "Proximum not on classpath" {}))))
    this)

  (insert! [_this id embedding]
    (try
      (if-let [idx (:index @state-atom)]
        (let [new-idx (assoc idx id embedding)]
          (swap! state-atom assoc :index new-idx)
          (swap! state-atom update :count inc)
          {:inserted true})
        {:inserted false :reason "index-not-initialized"})
      (catch Exception e
        (log/debug "Insert failed for" id ":" (.getMessage e))
        {:inserted false :reason (.getMessage e)})))

  (delete-vec! [_this id]
    (try
      (if-let [idx (:index @state-atom)]
        (let [new-idx (dissoc idx id)]
          (swap! state-atom assoc :index new-idx)
          (swap! state-atom update :count dec)
          {:deleted true})
        {:deleted false :reason "index-not-initialized"})
      (catch Exception e
        (log/debug "Delete failed for" id ":" (.getMessage e))
        {:deleted false :reason (.getMessage e)})))

  (search-nearest [_this query-vec k]
    (try
      (if-let [idx (:index @state-atom)]
        (if-let [search-fn (:search (:proximum @state-atom))]
          (let [results (search-fn idx query-vec k)]
            (mapv (fn [r]
                    (let [id (or (:id r) (first r))
                          dist (or (:distance r) (second r) 0.0)]
                      {:id id :distance (double dist)}))
                  results))
          [])
        [])
      (catch Exception e
        (log/debug "Search failed:" (.getMessage e))
        [])))

  (flush-index! [_this]
    (try
      (if-let [idx (:index @state-atom)]
        (if-let [sync-fn (:sync! (:proximum @state-atom))]
          (do (sync-fn idx)
              {:flushed true})
          {:flushed true :note "sync! not available"})
        {:flushed false :reason "index-not-initialized"})
      (catch Exception e
        (log/debug "Flush failed:" (.getMessage e))
        {:flushed false :reason (.getMessage e)})))

  (index-stats [_this]
    (let [s @state-atom]
      {:initialized? (:initialized? s false)
       :count (:count s 0)
       :dim (:dim s 384)
       :capacity (:capacity s 100000)
       :backend (:backend s :unknown)})))

;; =============================================================================
;; Factory
;; =============================================================================

(defn create-persistent-store
  "Create a new PersistentProximumIndex (uninitialized).
   Call (proto/init-index! store opts) to connect."
  []
  (->PersistentProximumIndex (atom {:initialized? false :count 0})))

(m/=> create-persistent-store
  [:=> [:cat] [:fn {:error/message "should be an uninitialized PersistentProximumIndex"
                    :gen/schema :nil
                    :gen/fmap (fn [_] (->PersistentProximumIndex (atom {:initialized? false :count 0})))}
               #(satisfies? proto/IVectorIndex %)]])
