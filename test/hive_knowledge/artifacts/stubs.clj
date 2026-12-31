;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.artifacts.stubs
  "Port stubs for the artifact verb tests: an in-memory file system with no
   delete operation (the protocol has none), memory stores (one that matches
   tags by substring and truncates, as a real backend may; one that pages),
   and a record schema port. Nothing is redefined."
  (:require [clojure.string :as str]
            [hive-knowledge.artifacts.fs-port :as fsp]
            [hive-spi.memory.decorate :as decorate]
            [hive-spi.memory.ports :as ports])
  (:import (java.nio.file Paths)))

(def root "/proj")
(def lane-dir "/proj/.hive/artifacts/lane-a")
(def sha-a (apply str (repeat 64 "a")))
(def sha-b (apply str (repeat 64 "b")))

(defn- norm [p] (str (.normalize (Paths/get ^String p (make-array String 0)))))

;; files: path -> {:sha :bytes :symlink? :mode}; links: skipped paths
;; files: path -> {:sha :bytes :symlink? :dir? :device? :real-path :mode}; links: skipped paths;
;; calls: atom of [op path], every fs call made, so a test can prove which
;; paths were never touched.
(defrecord StubFs [files links calls]
  fsp/IArtifactFs
  (stat [_ path]
    (swap! calls conj [:stat path])
    (if-let [f (get @files path)]
      {:exists? true :regular? (not (or (:dir? f) (:device? f))) :symlink? (boolean (:symlink? f))
       :bytes (:bytes f 10) :mtime "t0" :real-path (:real-path f path) :normal-path path
       :mode (:mode f "600")}
      {:exists? false :regular? false :symlink? false :bytes 0 :mtime nil
       :real-path nil :normal-path path :mode nil}))
  (hash-file [_ _root path]
    (swap! calls conj [:sha256 path])
    (if-let [f (get @files path)]
      (cond
        (:symlink? f)                {:status :symlink}
        (or (:dir? f) (:device? f))  {:status :not-regular-file}
        (> (:bytes f 10) 268435456)  {:status :too-large}
        (nil? (:sha f))              {:status :unreadable}
        :else                        {:status :ok :sha (:sha f) :bytes (:bytes f 10)})
      {:status :missing}))
  (canonical [_ path] (swap! calls conj [:canonical path]) (norm path))
  (find-project-root [_ dir] (when (str/starts-with? (str dir) root) root))
  (project-id [_ _] "proj-id")
  (scan-dir [_ dir]
    {:status :ok :root dir
     :files (vec (sort (filter #(str/starts-with? % (str dir "/")) (keys @files))))
     :symlinks (vec (sort (filter #(str/starts-with? % (str dir "/")) @links)))}))

(defn- tag-match? [substring? wanted have]
  (every? (fn [w] (some (fn [h] (if substring? (str/includes? h w) (= h w))) have)) wanted))

;; A flat store. :substring? matches tags like Milvus' LIKE "%tag%";
;; :cap truncates every answer to that many rows, silently.
(defn- matching [entries {:keys [type tags]} substring?]
  (->> (sort-by :id (vals entries))
       (filter #(or (nil? type) (= (name type) (name (:type %)))))
       (filter #(tag-match? substring? tags (:tags %)))))

;; A flat store with an honest count (IMemoryStoreCount), the positive
;; completeness claim of a non-paged store. :substring? matches tags like
;; Milvus' LIKE "%tag%"; :cap truncates every query-entries answer to that
;; many rows, silently, but the count stays true.
(defrecord StubStore [entries added opts]
  ports/IMemoryStore
  (add-entry! [_ entry]
    (let [id (str "m" (inc (count @entries)))]
      (swap! entries assoc id (assoc entry :id id))
      (swap! added conj entry)
      id))
  (get-entry [_ id] (get @entries id))
  (update-entry! [_ id u] (when (contains? @entries id) (get (swap! entries update id merge u) id)))
  (store-status [_] {:backend "stub" :entry-count (count @entries)})
  (query-entries [_ {:keys [limit] :as q}]
    (->> (matching @entries q (:substring? opts))
         (take (min (or limit 100) (or (:cap opts) Long/MAX_VALUE)))
         vec))
  ports/IMemoryStoreCount
  (count-entries [_ q] (count (matching @entries q (:substring? opts)))))

;; A store that CLAMPS its answers to :cap rows without saying so and offers
;; neither a paged read nor a count: nothing about it proves a short answer
;; is the whole answer.
(defrecord ClampingStore [entries added opts]
  ports/IMemoryStore
  (add-entry! [_ entry]
    (let [id (format "m%04d" (inc (count @entries)))]
      (swap! entries assoc id (assoc entry :id id))
      (swap! added conj entry)
      id))
  (get-entry [_ id] (get @entries id))
  (update-entry! [_ _ _] nil)
  (store-status [_] {:backend "stub"})
  (query-entries [_ {:keys [limit] :as q}]
    (->> (matching @entries q false)
         (take (min (or limit 100) (:cap opts 100)))
         vec)))

;; A store with the paged read: pages of :page rows, cursor = offset.
(defrecord PagedStore [entries added opts]
  ports/IMemoryStore
  (add-entry! [_ entry]
    (let [id (format "m%04d" (inc (count @entries)))]
      (swap! entries assoc id (assoc entry :id id))
      (swap! added conj entry)
      id))
  (get-entry [_ id] (get @entries id))
  (update-entry! [_ _ _] nil)
  (store-status [_] {:backend "stub" :entry-count (count @entries)})
  (query-entries [_ _] (throw (ex-info "the verbs must page, not query" {})))
  ports/IMemoryStorePage
  (query-page [_ {:keys [type tags limit cursor]}]
    (let [all (->> (sort-by :id (vals @entries))
                   (filter #(or (nil? type) (= (name type) (name (:type %)))))
                   (filter #(tag-match? (:substring? opts) tags (:tags %)))
                   vec)
          size (min (or limit 100) (:page opts 3))
          from (or cursor 0)
          to   (min (count all) (+ from size))]
      {:rows (subvec all from to)
       :next-cursor (when (< to (count all)) to)})))

(defn store
  ([] (store {}))
  ([opts] (->StubStore (atom {}) (atom []) opts)))

(defn paged-store
  ([] (paged-store {}))
  ([opts] (->PagedStore (atom {}) (atom []) opts)))

(defn clamping-store
  "A non-paged, non-counting store that clamps every answer to :cap rows."
  ([] (clamping-store {}))
  ([opts] (->ClampingStore (atom {}) (atom []) opts)))

(defn fs-calls
  "Every [op path] the stub fs of CTX was asked, in order."
  [ctx]
  @(:calls (:fs ctx)))

(def kinds [:screenshot :transcript :log :table :patch :data :report-binary])

(defn schema-port
  "A record schema port that needs no unreleased hive-spi."
  ([] (schema-port true))
  ([available?]
   {:available?   (constantly available?)
    :kinds        (constantly kinds)
    :valid?       (fn [r] (and (map? r) (string? (:artifact/path r)) (some? (:lane/id r))
                               (re-matches #"[0-9a-f]{64}" (str (:artifact/sha256 r)))))
    :explain      (fn [r] {:invalid (pr-str r)})
    :record->tags (fn [r]
                    (cond-> [(str "lane:" (:lane/id r))
                             (str "kind:" (name (:artifact/kind r)))
                             (str "sha:" (subs (:artifact/sha256 r) 0 12))]
                      (:card/id r) (conj (str "card:" (:card/id r)))
                      (:artifact/sensitive? r) (conj "sensitive")))}))

(defn trusted-record-store?
  "The test double of a CONCRETE record store adapter: the three flat stub
   records are; a reify, a wrapper or a filter is not."
  [st]
  (boolean (or (instance? StubStore st) (instance? PagedStore st) (instance? ClampingStore st))))

(defn ctx
  ([files] (ctx files {}))
  ([files {:keys [edges store-opts st root-dir schema links]
           :or {edges (atom []) store-opts {}} :as o}]
   {:store (or st (store store-opts))
    :fs (->StubFs (atom files) (atom (or links [])) (atom []))
    :project-root (if (contains? o :root-dir) root-dir root)
    :now-iso (constantly "2026-11-30T14:00:00Z")
    :schema (or schema (schema-port))
    :trusted-store? trusted-record-store?
    :link! (fn [from to rel pred] (swap! edges conj [from to rel pred]) (str "edge-" (count @edges)))}))

(defn put-entry!
  "Write a raw record entry straight into STORE, as a foreign writer would."
  [st lane path sha & [extra-tags]]
  (ports/add-entry! st {:type "artifact"
                        :content (pr-str {:artifact/path path :artifact/sha256 sha
                                          :artifact/bytes 1 :lane/id lane})
                        :tags (vec (concat [(str "lane:" lane) (str "sha:" (subs sha 0 12))] extra-tags))
                        :duration "medium"}))

(defn hiding-store
  "A store holding every entry that answers only the rows VISIBLE? lets
   through, silently, as the cloak visibility layer does: a decorator whose
   status says a call scope is enabled. The rows alone do not show it."
  [visible?]
  (let [inner (paged-store {:page 50})]
    (reify
      ports/IMemoryStore
      (add-entry! [_ e] (ports/add-entry! inner e))
      (get-entry [_ id] (ports/get-entry inner id))
      (update-entry! [_ _ _] nil)
      (query-entries [_ _] (throw (ex-info "the verbs must page" {})))
      (store-status [_] {:backend "stub" :call-scope :enabled})
      ports/IMemoryStorePage
      (query-page [_ o] (update (ports/query-page inner o) :rows #(filterv visible? %)))
      decorate/IStoreDecorator
      (inner-store [_] inner))))
