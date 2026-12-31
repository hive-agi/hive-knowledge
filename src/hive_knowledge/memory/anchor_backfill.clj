;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.memory.anchor-backfill
  "B1: anchor memory entries written before the IMemoryAnchors provider was
   registered, offline, through `anchors/anchor-write!*`.

   For each entry the content is mined for code references. A reference
   becomes an anchor only when BOTH gates hold:

     file path    the absolute path (a relative one is joined onto the
                  entry's project root) exists on disk AND carto has indexed
                  it (a per-file hash row carries its `file:` tag).
     qualified    carto resolves the qn to a location whose file exists on
     name         disk. The anchor target is the RAW qn string.

   Every entry is read, never changed: the only write is the KG
   `:applies-to` edge, and anchor-write!* skips the edges already present, so
   a run can be repeated. A run is RESUMABLE: ids are walked in sorted order,
   in batches, and the index of the next batch is saved after each one; a
   restarted run continues from it.

   `run!` with `:dry-run? true` (the default) writes NOTHING, neither edges
   nor the cursor, and reports what a real run would add.

   Strata: Sources (the injected lookups, `host-sources` is the live one),
   pure extraction and gating, the batch pipeline, and `run!`."
  (:refer-clojure :exclude [run!])
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-knowledge.guard.pred.project-scope :as ps]
            [hive-knowledge.host.memory-store :as host-store]
            [hive-knowledge.memory.anchors :as anchors]
            [hive-spi.memory.ports :as mem-ports]
            [malli.core :as m]
            [taoensso.timbre :as log]
            [hive-dsl.resolve :refer [try-resolve]]))

(def default-batch-size
  "Entries read, gated and written per batch."
  200)

(def max-refs-per-entry
  "References gated per entry. An entry naming more is a dump, not a note
   about a place in the code; its first refs are kept."
  24)

(def skipped-types
  "Entry types never anchored. Ingested corpus chunks name no code of ours."
  #{"ingestion" "ingestion-chunk"})

;; =============================================================================
;; Pure: extraction
;; =============================================================================

(def ^:private source-ext
  "clj|cljc|cljs|cljd|bb|edn|go|rs|zig|java|py|ts|tsx|js|el|sh|md")

(def ^:private abs-path-re
  (re-pattern (str "(?<![\\w.$/-])(/(?:[\\w.@+-]+/)+[\\w.@+-]+\\.(?:" source-ext "))(?![\\w])")))

(def ^:private rel-path-re
  (re-pattern (str "(?<![\\w.$/-])((?:src|test|dev|resources|bb|modules|e2e)/(?:[\\w.@+-]+/)*[\\w.@+-]+\\.(?:"
                   source-ext "))(?![\\w])")))

(def ^:private qn-re
  #"(?<![\w.$/:-])([a-z][a-z0-9-]*(?:\.[a-z0-9][a-z0-9_-]*)+)/([a-zA-Z*+!?<>=-][\w*+!?<>=.'-]*)")

(defn- trim-qn-name
  "A qn's name without trailing sentence punctuation. `!` and `?` stay: they
   end Clojure names (`swap!`, `empty?`)."
  [s]
  (str/replace s #"[.']+$" ""))

(defn extract-refs
  "Code references in `content`, in order of first appearance, deduplicated:
   [{:kind :abs-path|:rel-path|:qn :ref str}]. Pure."
  [content]
  (if-not (string? content)
    []
    (let [hits (concat
                (map (fn [mt] [(.start mt) :abs-path (.group mt 1)])
                     (let [mt (re-matcher abs-path-re content)]
                       (take-while some? (repeatedly #(when (.find mt) (.toMatchResult mt))))))
                (map (fn [mt] [(.start mt) :rel-path (.group mt 1)])
                     (let [mt (re-matcher rel-path-re content)]
                       (take-while some? (repeatedly #(when (.find mt) (.toMatchResult mt))))))
                (keep (fn [mt]
                        (let [nm (trim-qn-name (.group mt 2))]
                          (when (seq nm)
                            [(.start mt) :qn (str (.group mt 1) "/" nm)])))
                      (let [mt (re-matcher qn-re content)]
                        (take-while some? (repeatedly #(when (.find mt) (.toMatchResult mt)))))))]
      (->> hits
           (sort-by first)
           (map (fn [[_ kind ref]] {:kind kind :ref ref}))
           (distinct)
           (vec)))))

(defn- join-path [root rel]
  (str (str/replace root #"/+$" "") "/" rel))

(defn anchorable-entry?
  "True for an entry worth mining: an id, string content, and a type outside
   `skipped-types`."
  [entry]
  (and (string? (:id entry))
       (string? (:content entry))
       (not (contains? skipped-types (some-> (:type entry) name)))))

;; =============================================================================
;; Gating, over injected lookups
;; =============================================================================

(defn gate-ref
  "The anchor target `ref` earns, or nil when it fails a gate.

   `src` supplies:
     :project-root (fn [project-id] -> absolute dir | nil)
     :exists?      (fn [abs-path] -> bool)
     :carto-file?  (fn [abs-path] -> bool)
     :resolve-qn   (fn [qn] -> absolute file | nil)"
  [{:keys [project-root exists? carto-file? resolve-qn]} project-id {:keys [kind ref]}]
  (case kind
    :abs-path (when (and (exists? ref) (carto-file? ref)) ref)
    :rel-path (when-let [root (and project-id (project-root project-id))]
                (let [abs (join-path root ref)]
                  (when (and (exists? abs) (carto-file? abs)) abs)))
    :qn       (when-let [file (resolve-qn ref)]
                (when (exists? file) ref))
    nil))

(defn entry-anchors
  "[{:id :target}] that `entry` earns, deduplicated by target."
  [src entry]
  (if-not (anchorable-entry? entry)
    []
    (->> (extract-refs (:content entry))
         (take max-refs-per-entry)
         (keep #(gate-ref src (:project-id entry) %))
         (distinct)
         (mapv (fn [t] {:id (:id entry) :target t})))))

;; =============================================================================
;; Cursor
;; =============================================================================

(defn read-cursor
  "The saved {:next n :ids-count n} at `path`, or nil."
  [path]
  (when (and path (.isFile (io/file path)))
    (try (edn/read-string (slurp path))
         (catch Exception e
           (log/warn "anchor-backfill: unreadable cursor, starting over:" (ex-message e))
           nil))))

(defn- write-cursor! [path cursor]
  (when path
    (io/make-parents path)
    (spit path (pr-str cursor))))

;; =============================================================================
;; Pipeline
;; =============================================================================

(defn- dry-run-batch
  "What a write of `wanted` would add: present anchors are not counted."
  [edges wanted]
  (let [existing (if (seq wanted)
                   (anchors/-edges-to edges (into [] (comp (map :target) (distinct)) wanted) nil)
                   {})]
    (count (anchors/missing-anchors wanted existing))))

(defn- run-batch
  [{:keys [get-entries edges]} src dry-run? ids]
  (let [entries (vec (get-entries ids))
        per-entry (mapv #(entry-anchors src %) entries)
        wanted (into [] cat per-entry)
        new-or-written (if dry-run?
                         (dry-run-batch edges wanted)
                         (:written (anchors/anchor-write!* edges wanted)))]
    {:entries-read (count entries)
     :entries-anchored (count (filter seq per-entry))
     :anchors (count wanted)
     :new new-or-written
     :targets (into #{} (map :target) wanted)}))

(defn- add-stats [acc b]
  (-> acc
      (update :entries-read + (:entries-read b))
      (update :entries-anchored + (:entries-anchored b))
      (update :anchors + (:anchors b))
      (update :new + (:new b))
      (update :targets into (:targets b))
      (update :batches inc)))

(defn run!
  "Backfill anchors for every entry `sources` lists. Returns a report.

   `sources`: the gate lookups of `gate-ref` plus
     :entry-ids   (fn [] -> ids)            complete id listing
     :get-entries (fn [ids] -> entries)      batched read
     :edges       an anchors/IAnchorEdges

   opts:
     :dry-run?    default TRUE: write nothing, count what would be added
     :batch-size  default `default-batch-size`
     :cursor-file EDN path; a real run saves its progress there and resumes
     :max-batches stop after this many batches (a sampled dry run)

   Report: :dry-run? :ids-total :start :next :done? :batches :entries-read
   :entries-anchored :anchors :distinct-targets, and :would-write (dry run)
   or :written (real run)."
  ([sources] (run! sources {}))
  ([{:keys [entry-ids] :as sources}
    {:keys [dry-run? batch-size cursor-file max-batches]
     :or {dry-run? true batch-size default-batch-size}}]
   (let [ids (vec (sort (into #{} (filter string?) (entry-ids))))
         cursor (read-cursor cursor-file)
         start (if (and (not dry-run?) cursor (= (count ids) (:ids-count cursor)))
                 (:next cursor 0)
                 0)
         src (select-keys sources [:project-root :exists? :carto-file? :resolve-qn])
         batches (cond->> (partition-all batch-size (subvec ids (min start (count ids))))
                   max-batches (take max-batches))
         result (reduce (fn [acc batch]
                          (let [b (run-batch sources src dry-run? (vec batch))
                                acc (-> (add-stats acc b)
                                        (update :next + (count batch)))]
                            (when-not dry-run?
                              (write-cursor! cursor-file {:next (:next acc) :ids-count (count ids)}))
                            (log/info "anchor-backfill:" (:next acc) "/" (count ids)
                                      (if dry-run? "would write" "written") (:new acc))
                            acc))
                        {:entries-read 0 :entries-anchored 0 :anchors 0 :new 0
                         :targets #{} :batches 0 :next start}
                        batches)]
     (-> result
         (dissoc :targets :new)
         (assoc :dry-run? dry-run?
                :ids-total (count ids)
                :start start
                :done? (>= (:next result) (count ids))
                :distinct-targets (count (:targets result))
                (if dry-run? :would-write :written) (:new result))))))

;; =============================================================================
;; Boundary: the live sources
;; =============================================================================

(defn- file-project-id
  "Project id of the nearest manifest above `abs-path` (worktrees mapped
   onto their main checkout), or nil."
  [abs-path]
  (some-> (.getParent (io/file abs-path))
          ps/main-checkout
          (ps/manifests-above ps/read-manifest)
          first second :project-id))

(defn- memo1 [f]
  (let [cache (atom {})]
    (fn [k]
      (if (contains? @cache k)
        (get @cache k)
        (let [v (f k)] (swap! cache assoc k v) v)))))

(defn host-sources
  "Sources over the live host: the :default memory store, carto, the host
   KG and the filesystem. Every lookup is cached for the run. Throws when the
   host store cannot list its ids, since a backfill over a partial listing
   would silently skip entries."
  []
  (let [store (when (host-store/store-set?) (host-store/get-store))
        _ (when-not (and store (satisfies? mem-ports/IMemoryStoreScan store)
                         (satisfies? mem-ports/IMemoryStoreBatch store))
            (throw (ex-info "anchor-backfill: the :default memory store cannot scan and batch-read"
                            {:store (some-> store class str)})))
        scope-dir (try-resolve 'hive-carto.cartography.config/scope->project-dir)
        carto-q (try-resolve 'hive-carto.cartography.vectordb-facade/query-entries)
        resolve-qn (try-resolve 'hive-carto.artisan.carto.read.resolve/resolve-qn)]
    {:entry-ids (fn [] (mem-ports/scan-ids store {}))
     :get-entries (fn [ids] (mem-ports/get-entries store ids))
     :edges (anchors/->HostAnchorEdges)
     :exists? (memo1 (fn [p] (and (string? p) (.isFile (io/file ^String p)))))
     :project-root (memo1 (fn [pid]
                            (when scope-dir
                              (try (let [d (scope-dir pid)]
                                     (when (and (string? d) (.isDirectory (io/file ^String d))) d))
                                   (catch Throwable _ nil)))))
     :carto-file? (memo1 (fn [abs]
                           (boolean
                            (when carto-q
                              (try (seq (carto-q :tags ["carto" "hash" (str "file:" abs)]
                                                 :project-id (file-project-id abs)
                                                 :limit 1 :output-fields ["id"]))
                                   (catch Throwable e
                                     (log/debug "anchor-backfill: carto probe failed:" (ex-message e))
                                     nil))))))
     :resolve-qn (memo1 (fn [qn]
                          (when resolve-qn
                            (try (get-in (resolve-qn qn nil) [:location :file])
                                 (catch Throwable _ nil)))))}))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private Ref
  [:map [:kind [:enum :abs-path :rel-path :qn]] [:ref :string]])

(def ^:private Anchor
  [:map [:id :string] [:target :string]])

(m/=> extract-refs [:=> [:cat :any] [:vector Ref]])
(m/=> anchorable-entry? [:=> [:cat :any] :boolean])
(m/=> gate-ref [:=> [:cat :map [:maybe :string] Ref] [:maybe :string]])
(m/=> entry-anchors [:=> [:cat :map :any] [:vector Anchor]])
