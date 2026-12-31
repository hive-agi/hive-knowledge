(ns hive-working-memory.datalevin-store
  "A datalevin (LMDB) IWorkingMemoryStore: the adapter behind
   hive-spi.working-memory.ports for one host process.

   Layout. One datalog entity per [workspace-id key], identified by the
   UNIQUE `:wm/key` (the two parts joined by a NUL). The entity carries the
   workspace and entry key as plain attributes (so a delta can read revisions
   without parsing blobs), the store-minted `:wm/id` (unique by value, so two
   keys can never share an id), the per-key `:wm/revision` (a real long, the
   CAS unit) and `:wm/entry`, the pr-str of the whole WorkingEntry.

   Writes. put-cas! judges the write exactly as the hive-spi reference store
   does (terminal gate, create-may-not-be-terminal, transition table,
   :supersedes resolution, then the revision CAS) and lands it with
   `[:db.fn/cas eid :wm/revision expected next]` and the new blob in ONE
   transaction, so a reader never sees a bumped revision next to a stale
   blob, and a second process writing the same directory can only ever make
   this one's CAS fail (a conflict), never lose an update.

   A create cannot be a bare `:db.fn/cas nil->1`: on an entity that does not
   exist yet it returns normally and stores nothing. A create therefore
   upserts the unique key first (idempotent: an identity upsert), then runs
   the nil->next cas together with the blob in one transaction, which admits
   exactly one creator.

   Ordering. Judgement, transaction and watch dispatch for one key run under
   a striped lock (a fixed array of monitors, so memory does not grow with
   keys), and watchers are called on ONE daemon thread per store, fed in the
   order the lock admitted the writes. Watch delivery is therefore async and
   ordered per key, and a slow or throwing watcher never blocks or fails a
   writer.

   Limits, on purpose: watch! is in-process (datalevin has no change feed),
   and the striped lock orders writers of THIS process only; cross-process
   writers are still safe through the in-transaction CAS."
  (:require [clojure.edn :as edn]
            [datalevin.core :as d]
            [hive-spi.working-memory.entry :as entry]
            [hive-spi.working-memory.lifecycle :as lifecycle]
            [hive-spi.working-memory.ports :as ports]
            [clojure.string :as str])
  (:import (java.io Closeable)
           (java.util.concurrent ExecutorService Executors ThreadFactory TimeUnit)))

;; =============================================================================
;; Schema and keying
;; =============================================================================

(def schema
  "The datalog schema of a working-memory directory."
  {:wm/key       {:db/valueType :db.type/string :db/unique :db.unique/identity}
   :wm/workspace {:db/valueType :db.type/string}
   :wm/ekey      {:db/valueType :db.type/string}
   :wm/id        {:db/valueType :db.type/string :db/unique :db.unique/value}
   :wm/revision  {:db/valueType :db.type/long}
   :wm/entry     {:db/valueType :db.type/string}
   ;; one datom, written on the first open of an empty directory: what makes
   ;; a directory a working-memory store and not a foreign datalevin db
   :wm/meta      {:db/valueType :db.type/string :db/unique :db.unique/identity}})

(def marker
  "The :wm/meta value that marks a datalevin directory as a working-memory
   store."
  "hive-working-memory/store")

(defn dk
  "The datalog identity of [WORKSPACE-ID KEY]: both parts joined by a NUL.
   A NUL inside either part would let two different pairs share one identity
   (\"w\\u0000a\" + \"b\" and \"w\" + \"a\\u0000b\"), so either part carrying
   one is refused as ex-info {:error :wm/invalid-entry :reason :nul-in-id}.
   Pure."
  [workspace-id key]
  (when (or (str/includes? (str workspace-id) "\u0000")
            (str/includes? (str key) "\u0000"))
    (throw (ports/refusal :wm/invalid-entry
                          "workspace id and key may not contain a NUL"
                          {:reason :nul-in-id})))
  (str workspace-id "\u0000" key))

(defn- read-entry
  "The WorkingEntry a stored blob holds. Read with clojure.edn, never
   clojure.core/read-string: the blob is data, not code."
  [s]
  (when s (edn/read-string s)))

(defn- eid-of [db k]
  (d/q '[:find ?e . :in $ ?k :where [?e :wm/key ?k]] db k))

(defn- entry-at [db k]
  (read-entry (d/q '[:find ?v . :in $ ?k :where [?e :wm/key ?k] [?e :wm/entry ?v]] db k)))

(defn- entry-by-id
  "The stored entry whose minted id is ID, or nil."
  [db id]
  (read-entry (d/q '[:find ?v . :in $ ?id :where [?e :wm/id ?id] [?e :wm/entry ?v]] db id)))

(defn- blob-of
  "The stored blob of the entity EID, or nil."
  [db eid]
  (:v (first (d/datoms db :eav eid :wm/entry))))

(defn- read-unseen
  "Parse the blobs of UNSEEN ([ekey revision eid] rows, in key order) one at
   a time, and stop once OPTS's caps are met: the entries that fit, plus the
   first one that does not (so entry/delta-of applies the caps and its
   progress floor to exactly what it would have seen). Answers {:entries
   [...] :more? bool}, :more? true when rows were left unparsed. Unbounded
   OPTS parses every row. A page therefore parses about as many blobs as it
   delivers, however large the workspace."
  [db unseen opts]
  (let [max-entries (:max-entries opts)
        max-chars (:max-chars opts)]
    (loop [rows (seq unseen) out [] chars 0]
      (if-let [[_ _ eid] (first rows)]
        (if-let [e (read-entry (blob-of db eid))]
          (let [nchars (+ chars (entry/entry-size e))
                out (conj out e)]
            (if (or (and max-entries (> (count out) max-entries))
                    (and max-chars (> nchars max-chars)))
              {:entries out :more? (boolean (next rows))}
              (recur (next rows) out nchars)))
          (recur (next rows) out chars))
        {:entries out :more? false}))))

;; =============================================================================
;; Judgement (pure)
;; =============================================================================

(defn supersedes-resolves?
  "True when TARGET (the entry SUPERSEDES-ID names) is a terminal entry of
   WORKSPACE-ID at a key other than KEY. A supersession replaces a settled or
   abandoned claim; naming an id nobody minted, a live entry, or the key's own
   entry is not one. Pure."
  [target workspace-id key]
  (boolean
   (and target
        (= workspace-id (:workspace-id target))
        (not= key (:key target))
        (entry/terminal? target))))

(defn judge
  "The verdict for writing NORMALIZED over CURRENT (the entry the key holds,
   or nil) under EXPECTED-REVISION, given SUPERSEDED (the entry
   :supersedes names, or nil). Answers {:write stamped-entry} or a refused
   PutResult. The order equals the hive-spi reference store's, so both stores
   answer the same :error for the same write. Pure apart from the id and
   clock `entry/stamp` reads."
  [normalized current expected-revision superseded]
  (let [new-status (:status normalized)
        cur-status (:status current)]
    (cond
      ;; terminal is immutable, FULL STOP: the gate reads CURRENT, never
      ;; entry/supersedes?, so a self-supersession is refused too.
      (entry/terminal? current)
      {:ok? false :error :wm/terminal :current current}

      (and (nil? current) (entry/terminal? normalized))
      {:ok? false :error :wm/invalid-transition :current nil}

      (and (some? current)
           (not= new-status cur-status)
           (not (lifecycle/allowed? cur-status new-status)))
      {:ok? false :error :wm/invalid-transition :current current}

      (and (some? (:supersedes normalized))
           (not (supersedes-resolves? superseded (:workspace-id normalized)
                                      (:key normalized))))
      {:ok? false :error :wm/not-found :current current}

      (entry/cas-ok? current expected-revision)
      {:write (entry/stamp normalized current)}

      :else
      {:ok? false :error :wm/revision-conflict :current current})))

;; =============================================================================
;; Watch dispatch
;; =============================================================================

(defn- daemon-executor
  "One daemon thread: watchers run on it in submission order."
  ^ExecutorService []
  (Executors/newSingleThreadExecutor
   (reify ThreadFactory
     (newThread [_ r]
       (doto (Thread. ^Runnable r "hive-working-memory-watch")
         (.setDaemon true))))))

(defn- dispatch-watchers!
  "Queue every watcher of K with STORED on EXECUTOR. A throwing watcher is
   dropped: the write already landed. Called under K's stripe lock, so the
   queue order is the write order."
  [^ExecutorService executor watchers k stored]
  (when-let [fs (seq (get @watchers k))]
    (try
      (.execute executor
                (fn []
                  (doseq [f fs]
                    ;; re-read at delivery: a watcher cancelled while this
                    ;; delivery waited in the queue is not called
                    (when (some #(identical? % f) (get @watchers k))
                      (try (f stored) (catch Throwable _ nil))))))
      (catch java.util.concurrent.RejectedExecutionException _ nil))))

;; =============================================================================
;; Transactions
;; =============================================================================

(defn- tx-error
  "The :error keyword datalevin put in the ex-data of EX or of its cause
   (datalevin 1.2.7 throws {:error :transact/cas} and {:error
   :transact/unique}), or nil."
  [^Throwable ex]
  (some (fn [^Throwable t] (when t (:error (ex-data t))))
        [ex (ex-cause ex)]))

(defn- tx-message
  "The messages of EX and its cause, for an exception that carries no ex-data."
  [^Throwable ex]
  (str (ex-message ex) " " (some-> ex ex-cause ex-message)))

(defn- cas-failed?
  "True when EX is datalevin refusing a :db.fn/cas. Read from ex-data; the
   message is matched only when no ex-data names an error, and then on
   datalevin's own wording, never on a bare \"cas\" (cast, case, because)."
  [^Throwable ex]
  (if-let [e (tx-error ex)]
    (= :transact/cas e)
    (boolean (re-find #":db\.fn/cas failed" (tx-message ex)))))

(defn- unique-failed?
  "True when EX is datalevin refusing a unique-attribute violation. Read from
   ex-data, else from datalevin's message wording."
  [^Throwable ex]
  (if-let [e (tx-error ex)]
    (= :transact/unique e)
    (boolean (re-find #"because of unique constraint" (tx-message ex)))))

(defn render-blob
  "The blob STORED is kept as: its pr-str under fixed print bindings, so a
   caller's *print-length* or *print-level* (an nREPL print option, say)
   cannot truncate it into `{... ...}`, and read back once: a blob that does
   not read back as STORED is refused as {:error :wm/invalid-entry} before
   anything is written, never persisted to poison every later delta."
  ^String [stored]
  (let [s (binding [*print-length* nil
                    *print-level* nil
                    *print-meta* false
                    *print-dup* false
                    *print-namespace-maps* false
                    *print-readably* true]
            (pr-str stored))]
    (when-not (= stored (try (read-entry s) (catch Exception _ ::unreadable)))
      (throw (ports/refusal :wm/invalid-entry "entry does not round-trip as EDN"
                            {:reason :blob-round-trip})))
    s))

(defn- transact-write!
  "Land STORED at K with the revision CAS and the blob in ONE transaction.
   CURRENT nil is a create: the key is upserted first (no revision, no blob,
   so readers keep answering nil), then cas nil->next with the blob. A crash
   or a lost race between those two transactions leaves an entity with a key
   and no revision or blob: harmless, since every read filters on
   :wm/revision and :wm/entry, and the next create reuses the entity."
  [conn k stored current]
  (let [next-rev (long (:revision stored))
        blob {:wm/entry (render-blob stored)}]
    (if (nil? current)
      (do (d/transact! conn [{:wm/key k
                              :wm/workspace (:workspace-id stored)
                              :wm/ekey (:key stored)}])
          (let [eid (eid-of (d/db conn) k)]
            (d/transact! conn [[:db.fn/cas eid :wm/revision nil next-rev]
                               (assoc blob :db/id eid :wm/id (:id stored))])))
      (let [eid (eid-of (d/db conn) k)]
        (d/transact! conn [[:db.fn/cas eid :wm/revision (long (:revision current)) next-rev]
                           (assoc blob :db/id eid)])))))

(defn- land!
  "Transact STORED over CURRENT at K in STORE and answer the PutResult. The
   judge has already passed; what can still refuse is the database. The
   in-transaction CAS refuses a CURRENT that went stale after it was read
   (another writer moved the key first) and answers :wm/revision-conflict with
   the entry the key holds now; the unique :wm/id answers :wm/duplicate-id.
   Watchers are queued only for a write that landed. Called under K's stripe."
  [{:keys [conn executor watchers]} k stored current]
  (try
    (transact-write! conn k stored current)
    (dispatch-watchers! executor watchers k stored)
    {:ok? true :entry stored}
    (catch Exception ex
      (let [now (entry-at (d/db conn) k)]
        (cond
          (and (cas-failed? ex)
               (not= (:revision now) (:revision current)))
          {:ok? false :error :wm/revision-conflict :current now}

          (unique-failed? ex)
          {:ok? false :error :wm/duplicate-id :current current}

          :else (throw ex))))))

(def ^:private stripe-count 64)

;; =============================================================================
;; One core per directory
;; =============================================================================
;;
;; LMDB must not open one environment twice in a process, and datalevin's
;; get-conn hands back the SAME connection for a directory it already holds,
;; so a second store that closed "its" connection would close the first
;; one's. Two stores on one directory would also hold two stripe sets and two
;; watcher maps: a write through one would never reach a watch armed on the
;; other. So every open of a directory shares ONE core (connection, stripes,
;; watchers, watch thread), held in a registry keyed by the directory's real
;; path with a count of the handles open on it. Each open answers its own
;; handle; closing a handle cancels the watches armed through it and releases
;; it once, and the last release closes the core.

(defn- canonical-path
  "The real path of the directory PATH, created when absent, so two spellings
   of one directory (a relative path, a symlink) name the same core."
  ^String [path]
  (let [f (java.io.File. ^String path)]
    (.mkdirs f)
    (str (.toRealPath (.toPath f) (make-array java.nio.file.LinkOption 0)))))

(defonce ^:private registry
  ;; real path -> {:core core :refs n :opts opts}
  (atom {}))

(def ^:private registry-lock (Object.))

(defn- foreign-directory!
  "Refuse the directory REAL-PATH as not a working-memory store."
  [real-path]
  (throw (ports/refusal :wm/store-unavailable
                        "directory is not a working-memory store"
                        {:reason :foreign-directory
                         :path real-path})))

(defn- datalevin-holds?
  "True unless datalevin positively reports that it holds no connection to
   REAL-PATH in this JVM. get-conn answers the connection it already holds
   for a directory, so a refused directory must only be closed when nobody
   else opened it. datalevin keeps that table in a private var; when it is
   not readable the answer is true, and a refused open leaks one connection
   rather than close another holder's."
  [real-path]
  (let [v (resolve 'datalevin.conn/connections)
        held (when (and v (instance? clojure.lang.IDeref @v)) @@v)]
    (if (map? held) (contains? held real-path) true)))

(defn- claim-directory!
  "CONN over REAL-PATH with the working-memory schema installed, when the
   directory is ours: it carries the marker, or it is empty and the marker is
   written now. A datalevin database without the marker (a KG slot, another
   tool's store) is refused before anything is installed in it, and its
   connection is closed when this open made it (HELD-BEFORE? false)."
  [conn real-path held-before?]
  (let [db (d/db conn)]
    (cond
      (d/q '[:find ?e . :in $ ?m :where [?e :wm/meta ?m]] db marker)
      (do (d/update-schema conn schema) conn)

      (or (seq (d/datoms db :eav))
          ;; an attribute outside :db/* and :wm/* is another tool's schema;
          ;; :wm/* alone, with no datom, is a first open of ours that died
          ;; before its marker landed, and is claimed again
          (some #(not (#{"db" "wm"} (namespace %))) (keys (d/schema conn))))
      (do (when-not held-before? (d/close conn))
          (foreign-directory! real-path))

      :else
      (do (d/update-schema conn schema)
          (d/transact! conn [{:wm/meta marker}])
          conn))))

(defn- open-core
  "A fresh core over the directory REAL-PATH. The directory must be empty,
   or a working-memory store (it carries the marker datom first open wrote):
   anything else, a datalevin database without the marker or a directory of
   other files, is refused as {:error :wm/store-unavailable :reason
   :foreign-directory}, and nothing is written to it."
  [real-path opts]
  (let [files (set (.list (java.io.File. ^String real-path)))]
    (when (and (seq files) (not (contains? files "data.mdb")))
      (foreign-directory! real-path))
    (let [held-before? (datalevin-holds? real-path)]
      {:conn (claim-directory! (d/get-conn real-path nil opts) real-path held-before?)
       :watchers (atom {})
       :stripes (object-array (repeatedly stripe-count #(Object.)))
       :executor (daemon-executor)
       :path real-path})))

(defn- shut-core!
  "Stop CORE's watch thread (queued deliveries get 2 s) and close its
   connection."
  [{:keys [^ExecutorService executor conn]}]
  (.shutdown executor)
  (try (.awaitTermination executor 2 TimeUnit/SECONDS)
       (catch InterruptedException _ nil))
  (try (d/close conn) (catch Exception _ nil))
  nil)

(defn- acquire!
  "The core of the directory PATH, opened when no handle holds it, with its
   handle count raised by one. A directory already open with other OPTS is
   refused: the second opener would silently get the first one's."
  [path opts]
  (let [real (canonical-path path)
        opts (or opts {})]
    (locking registry-lock
      (if-let [held (get @registry real)]
        (if (= opts (:opts held))
          (do (swap! registry update-in [real :refs] inc)
              (:core held))
          (throw (ports/refusal :wm/store-unavailable
                                "directory is already open with other opts"
                                {:reason :opts-mismatch})))
        (let [core (open-core real opts)]
          (swap! registry assoc real {:core core :refs 1 :opts opts})
          core)))))

(defn- release!
  "Lower CORE's handle count by one; the last release closes it."
  [core]
  (locking registry-lock
    (let [real (:path core)
          held (get @registry real)]
      (when (identical? core (:core held))
        (if (> (long (:refs held)) 1)
          (swap! registry update-in [real :refs] dec)
          (do (swap! registry dissoc real)
              (shut-core! core)))))))

;; =============================================================================
;; The store
;; =============================================================================

(defn- live-core
  "CORE of a handle that is still open; a closed handle is refused."
  [core closed?]
  (when @closed?
    (throw (ports/refusal :wm/store-unavailable "store is closed" {:reason :closed})))
  core)

(defrecord DatalevinStore [core cancels closed?]
  ports/IWorkingMemoryStore
  (get-entry [_ workspace-id key]
    (let [{:keys [conn]} (live-core core closed?)]
      (entry-at (d/db conn) (dk workspace-id key))))

  (put-cas! [_ e expected-revision]
    ;; normalize mints :id (the writer's is ignored) and throws
    ;; :wm/invalid-entry for a malformed or oversize entry.
    (let [{:keys [conn stripes] :as core} (live-core core closed?)
          normalized (entry/normalize e)
          workspace-id (:workspace-id normalized)
          key (:key normalized)
          k (dk workspace-id key)
          lock (aget ^objects stripes (mod (hash k) stripe-count))]
      (locking lock
        (let [db (d/db conn)
              current (entry-at db k)
              superseded (some->> (:supersedes normalized) (entry-by-id db))
              verdict (judge normalized current expected-revision superseded)]
          (if-let [stored (:write verdict)]
            (land! core k stored current)
            verdict)))))

  (watch! [_ workspace-id key f]
    (let [{:keys [watchers]} (live-core core closed?)
          k (dk workspace-id key)
          cancel (fn cancel []
                   (swap! watchers (fn [m]
                                     (let [fs (vec (remove #(identical? % f) (get m k)))]
                                       (if (seq fs) (assoc m k fs) (dissoc m k)))))
                   (swap! cancels disj cancel)
                   nil)]
      (swap! watchers update k (fnil conj []) f)
      (swap! cancels conj cancel)
      cancel))

  (delta-since [_ workspace-id cursor opts]
    ;; Read [key revision eid] first and parse only the blobs the cursor has
    ;; not seen, so an idle reader costs one index query, not N parses.
    (let [{:keys [conn]} (live-core core closed?)
          db (d/db conn)
          rows (d/q '[:find ?ek ?r ?e
                      :in $ ?w
                      :where [?e :wm/workspace ?w] [?e :wm/ekey ?ek] [?e :wm/revision ?r]]
                    db workspace-id)
          unseen (->> rows
                      (filter (fn [[ek r _]] (entry/changed-since? {:revision r} (get cursor ek))))
                      (sort-by first))
          {:keys [entries more?]} (read-unseen db unseen opts)
          delta (entry/delta-of workspace-id entries cursor opts)]
      ;; entries past the overflow were never parsed: still unseen, so the
      ;; answer is truncated whatever delta-of could count
      (cond-> delta more? (assoc :truncated? true))))

  Closeable
  (close [_]
    ;; once per handle: cancel the watches armed through it, then release it
    (when (compare-and-set! closed? false true)
      (doseq [cancel @cancels] (cancel))
      (release! core))
    nil))

(defn open
  "A handle on the working-memory store in the datalevin directory PATH,
   created when absent. OPTS is forwarded to datalevin.core/get-conn.

   Every open of one directory in this JVM shares one store: a write through
   any handle is seen by every handle, watches included. A directory already
   open with other OPTS is refused as ex-info {:error :wm/store-unavailable
   :reason :opts-mismatch}. Each handle is closed once by its opener
   (`close!`, or with-open: it is Closeable); the last close closes the
   directory."
  ([path] (open path nil))
  ([path opts]
   (->DatalevinStore (acquire! path opts) (atom #{}) (atom false))))

(defn close!
  "Close the handle STORE: cancel the watches armed through it and release
   it; the last handle of a directory closes the directory. Safe to call
   twice: a handle releases at most once."
  [store]
  (when store (.close ^Closeable store))
  nil)

(defn store?
  "True when X is a DatalevinStore."
  [x]
  (instance? DatalevinStore x))

(defn path
  "The real path of the directory the handle STORE is open on."
  [store]
  (:path (:core store)))
