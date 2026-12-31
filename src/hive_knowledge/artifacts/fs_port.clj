;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.artifacts.fs-port
  "Boundary: the file system the artifact verbs touch, behind one protocol.

   The protocol is READ-ONLY by design: it has no operation that deletes,
   moves, writes or truncates a file, so no verb on top of it can. A deleting
   verb is a separate card and needs the operator's approval first.

   Every fn takes the port first, so the verbs run against a stub in tests and
   against `local-fs` live. The decisions (is this path allowed, which files
   are debris candidates) are made by hive-knowledge.artifacts.core; this
   namespace only stats, hashes, canonicalises, finds the project root and
   walks a directory without ever following a symbolic link.

   HASHING (`hash-file`) is race-free and bounded. The artifacts root is opened
   once as a SecureDirectoryStream; every path segment is walked through that
   handle with NOFOLLOW, and the leaf is opened through the same handle, so a
   writer swapping a parent for a link cannot make the read leave the root.
   The stat-open-hash runs on a daemon worker with a deadline, a semaphore caps
   the workers a blocked open can leak, and the byte cap is enforced on the
   bytes actually read."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-knowledge.artifacts.core :as core]
            [malli.core :as m])
  (:import (java.nio ByteBuffer)
           (java.nio.channels ReadableByteChannel)
           (java.nio.file Files LinkOption Path Paths SecureDirectoryStream StandardOpenOption)
           (java.nio.file.attribute BasicFileAttributeView BasicFileAttributes)
           (java.security MessageDigest)
           (java.util.concurrent CompletableFuture Semaphore TimeUnit TimeoutException)
[java.nio.file NoSuchFileException]
[java.nio.file.attribute FileAttribute]))

(defprotocol IArtifactFs
  (stat [fs path]
    "What PATH is: {:exists? :regular? :symlink? :bytes :mtime :real-path
     :normal-path :mode}. Never throws; a path that cannot be read answers
     {:exists? false}. :symlink? is true when PATH or any parent of it is a
     symbolic link.")
  (hash-file [fs root path]
    "The sha256 of the file at PATH, read ONLY from inside ROOT (the artifacts
     root), race-free: ROOT is opened once as a directory handle and PATH's
     segments are walked through that handle without following a link, so no
     swap of a parent or the leaf can make the read leave ROOT. Answers
     {:status :ok :sha hex :bytes n} or {:status s} with s one of :missing
     :outside-root :symlink :not-regular-file :too-large :changed-during-read
     :hardlinked :read-timeout :read-busy :unsupported-fs :unreadable; nothing
     is read unless the status is :ok. :hardlinked is a regular file with more
     than one name (link count > 1): its bytes are never read. The count is the
     POSIX nlink; on a CIFS or a FUSE mount it may not be meaningful, so a
     linked file there can be read, or refused, for the wrong reason. Never
     throws, never blocks past a deadline.")
  (canonical [fs path]
    "The canonical form of PATH: the real path of its parent directory plus
     the leaf name, the leaf itself never resolved (NOFOLLOW). nil when the
     parent does not exist.")
  (find-project-root [fs dir]
    "The nearest directory at or above DIR holding .hive-project.edn or .git,
     as a canonical string; nil when there is none.")
  (project-id [fs root]
    "The :project-id string of ROOT's .hive-project.edn, or nil when the file
     is absent, unreadable or names none. Reads one file; writes nothing.")
  (scan-dir [fs dir]
    "Walk DIR through directory handles NOFOLLOW, never descending through a
     symbolic link. {:status :ok :root real-path-of-DIR :files [regular files]
     :symlinks [links met, any kind, not followed] :others [FIFOs, devices,
     sockets] :errors [paths the walk could not read or open, or that changed
     identity, or lie deeper than `max-scan-depth`] :aliases [a file or
     directory whose fileKey was already listed] :hardlinks [regular files
     whose link count is above 1, listed in :files or :aliases too]
     :truncated? bool}, every list
     sorted. Every path is LEXICAL: DIR plus the names walked, never resolved,
     so it can be compared with other lexical paths with no further file system
     call. At most `max-scan-entries` entries are counted; :truncated? true
     says the cap ended the walk. {:status :missing} for a missing DIR;
     :children-changed? true when the fileKey of a DIRECT child changed, or a
     direct child appeared or vanished, across the walk (ancestor moved, parent
     swapped for a link to a like directory): the lane is then suspect
     (:lane-changed-during-scan). {:status :symlink-root} when DIR itself is a
     symbolic link; {:status :unsupported-fs} when the file system has no
     secure directory handle or no `unix` attribute view (no link count); a
     link count is the POSIX nlink, which on CIFS and FUSE may not be
     meaningful;
     {:status :scan-failed} when the walk failed or DIR changed identity."))

(def Stat
  "What `stat` answers."
  [:map
   [:exists? :boolean] [:regular? :boolean] [:symlink? :boolean]
   [:bytes nat-int?]
   [:real-path [:maybe :string]] [:normal-path [:maybe :string]]
   [:mode [:maybe :string]]])

(def nofollow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
(def follow (make-array LinkOption 0))

(defn- ->path ^Path [^String p] (Paths/get p (make-array String 0)))

(defn- unix-view?
  "Whether the file system of P offers the `unix` attribute view (dev, ino,
   nlink). Without it a hard link cannot be seen, so a scan answers
   {:status :unsupported-fs}."
  [^Path p]
  (contains? (.supportedFileAttributeViews (.getFileSystem p)) "unix"))

(defn- link-count
  "{:key fileKey :nlink n} of the entry at the lexical path P, read by path
   NOFOLLOW in ONE `unix` attribute read; nil when it cannot be read (gone,
   permission denied, any I/O error). Throws when the `unix` view is absent:
   callers check `unix-view?` first.

   N is the POSIX link count. On a CIFS or a FUSE mount it may not be
   meaningful (a stale server count, or one constant for the whole mount), so
   a file there can be reported :hardlinked, or read, for the wrong reason. On
   Linux the `unix` view is offered by the provider for every mount that has
   one, so the view check cannot tell such a mount apart."
  [^Path p]
  (try (let [m (Files/readAttributes p "unix:fileKey,nlink" ^"[Ljava.nio.file.LinkOption;" nofollow)]
         {:key (get m "fileKey") :nlink (long (get m "nlink" 0))})
       (catch java.io.IOException _ nil)))

(defn- mode-string
  "The POSIX permission digits of PATH as \"600\", or nil off POSIX."
  [^Path p]
  (try
    (let [perms (Files/getPosixFilePermissions p nofollow)
          s     (set (map str perms))
          digit (fn [r w x] (+ (if (s r) 4 0) (if (s w) 2 0) (if (s x) 1 0)))]
      (str (digit "OWNER_READ" "OWNER_WRITE" "OWNER_EXECUTE")
           (digit "GROUP_READ" "GROUP_WRITE" "GROUP_EXECUTE")
           (digit "OTHERS_READ" "OTHERS_WRITE" "OTHERS_EXECUTE")))
    (catch Exception _ nil)))

(defn- any-link?
  "True when P or any parent directory of it is a symbolic link."
  [^Path p]
  (loop [q p]
    (cond (nil? q) false
          (Files/isSymbolicLink q) true
          :else (recur (.getParent q)))))

(defn- canonical-path
  "Real path of P's parent plus P's leaf name; nil when the parent is absent."
  ^Path [^Path p]
  (let [n (.normalize p)
        parent (.getParent n)]
    (cond
      (nil? parent) n
      :else (.resolve (.toRealPath parent follow) (.getFileName n)))))

(defn- relative-segments
  "The path segments of PATH below ROOT, or nil. Refused BEFORE any I/O: PATH
   must be absolute, lie strictly under ROOT, and every segment must be a plain
   name (no empty, `.` or `..` segment, no NUL)."
  [root path]
  (when (and (string? root) (string? path) (str/starts-with? path "/"))
    (let [prefix (str (str/replace root #"/+$" "") "/")]
      (when (str/starts-with? path prefix)
        (let [segs (str/split (subs path (count prefix)) #"/" -1)]
          (when (every? #(and (seq %) (not= "." %) (not= ".." %)
                              (not (str/includes? % "\u0000")))
                        segs)
            (vec segs)))))))

(defn- attrs-of
  "The attributes of the entry SP of directory handle D, never following a
   link; nil when there is no such entry."
  ^BasicFileAttributes [^SecureDirectoryStream d ^Path sp]
  (try (.readAttributes ^BasicFileAttributeView
                        (.getFileAttributeView d sp BasicFileAttributeView nofollow))
       (catch NoSuchFileException _ nil)))

(defn- descend
  "The directory handle of the entry SP of D (opened NOFOLLOW), or a status map."
  [^SecureDirectoryStream d ^Path sp]
  (try (.newDirectoryStream d sp nofollow)
       (catch java.io.IOException _ {:status :changed-during-read})))

(def ^:private read-opts #{StandardOpenOption/READ LinkOption/NOFOLLOW_LINKS})

(defn- digest-channel
  "{:status :ok :sha :bytes} of everything CH yields, or {:status :too-large}
   as soon as more than MAX-BYTES were READ (the cap is on the bytes actually
   read, whatever the stat said), or {:status :read-timeout} once CANCELLED?."
  [^ReadableByteChannel ch cancelled?]
  (let [md  (MessageDigest/getInstance "SHA-256")
        buf (ByteBuffer/allocate 65536)]
    (loop [total 0]
      (.clear buf)
      (let [n (.read ch buf)]
        (cond
          (cancelled?) {:status :read-timeout}
          (neg? n) {:status :ok :bytes total
                    :sha (apply str (map #(format "%02x" (bit-and % 0xff)) (.digest md)))}
          (> (+ total n) core/max-bytes) {:status :too-large}
          :else (do (.update md (.array buf) 0 n) (recur (+ total n))))))))

(defn- hash-leaf
  "Stat the leaf SP through directory handle D, open it through the same
   handle, stat again: the file hashed is the file that was statted.

   Before any byte is read, the link count of the leaf is read by its LEXICAL
   path LEX, NOFOLLOW, in one `unix` attribute read: a regular file with more
   than one name answers {:status :hardlinked} and is never opened, so no
   answer carries the sha of an inode that has a name elsewhere (possibly
   outside the artifacts root). A fileKey that differs from the one read
   through the handle answers :changed-during-read. The count is read before
   the hash: a link made between the two reads is not seen here; the next
   reap of the lane sees it (:hardlink-in-lane)."
  [^SecureDirectoryStream d ^Path sp ^Path lex cancelled?]
  (let [a (attrs-of d sp)
        k (some-> a .fileKey)]
    (cond
      (nil? a)                         {:status :missing}
      (.isSymbolicLink a)              {:status :symlink}
      (not (.isRegularFile a))         {:status :not-regular-file}
      (> (.size a) core/max-bytes)     {:status :too-large}
      (nil? k)                         {:status :unsupported-fs}
      :else
      (let [lc (link-count lex)]
        (cond
          (or (nil? lc) (not= k (:key lc))) {:status :changed-during-read}
          (> (:nlink lc) 1)                 {:status :hardlinked}
          :else
          (with-open [ch (.newByteChannel d sp read-opts (make-array FileAttribute 0))]
            (let [a2 (attrs-of d sp)]
              (if (and a2 (.isRegularFile a2) (= k (.fileKey a2)))
                (let [r (digest-channel ch cancelled?)
                      a3 (attrs-of d sp)]
                  (if (and (= :ok (:status r))
                           (not (and a3 (.isRegularFile a3) (= k (.fileKey a3)))))
                    {:status :changed-during-read}
                    r))
                {:status :changed-during-read}))))))))

(defn- hash-under-root
  "Open ROOT once as a SecureDirectoryStream and walk SEGS below it through
   that handle, NOFOLLOW at every step; hash the leaf (see hash-leaf). ROOT
   must be its own real path. Every handle is closed on every path."
  [^String root segs cancelled?]
  (let [opened (java.util.ArrayList.)
        track! (fn [x] (when (instance? java.io.Closeable x) (.add opened x)) x)]
    (try
      (let [rp   (.normalize (->path root))
            real (.toRealPath rp follow)]
        (if-not (= (str real) (str rp))
          {:status :symlink}
          (let [ds (track! (Files/newDirectoryStream real))
                fsys (.getFileSystem real)]
            (if-not (and (instance? SecureDirectoryStream ds) (unix-view? real))
              {:status :unsupported-fs}
              (loop [^SecureDirectoryStream d ds, [seg & more] segs]
                (let [sp (.getPath fsys ^String seg (make-array String 0))]
                  (if (nil? more)
                    (hash-leaf d sp (reduce (fn [^Path a ^String s] (.resolve a s)) real segs) cancelled?)
                    (let [a (attrs-of d sp)]
                      (cond
                        (nil? a)                 {:status :missing}
                        (.isSymbolicLink a)      {:status :symlink}
                        (not (.isDirectory a))   {:status :not-regular-file}
                        :else
                        (let [nd (track! (descend d sp))]
                          (if (map? nd) nd (recur nd more))))))))))))
      (finally
        (doseq [^java.io.Closeable c (reverse (vec opened))]
          (try (.close c) (catch Exception _ nil)))))))

(def read-deadline-ms
  "How long one stat-open-hash may take before the verb answers :read-timeout
   for that record and goes on."
  30000)

(def max-hash-workers
  "Most hash workers alive at once. An open on a FIFO cannot be interrupted, so
   a timed-out worker may stay blocked; once this many are alive no new one is
   started and the answer is :read-busy, so leaked workers cannot grow."
  4)

(defonce ^:private worker-permits (Semaphore. max-hash-workers))

(defonce ^:private worker-seq (atom 0))

(defn hash-permits-available
  "Free hash worker slots (for tests and diagnostics)."
  []
  (.availablePermits ^Semaphore worker-permits))

(defn- hash-with-deadline
  "Run (hash-under-root ROOT SEGS) on a DAEMON worker and wait at most
   DEADLINE-MS. {:status :read-busy} when every worker slot is taken (no thread
   is started); {:status :read-timeout} when the deadline passes. The slot is
   released only when the worker really ends, so a worker blocked in open(2)
   keeps its slot and is never replaced by an unbounded number of new ones."
  [root segs deadline-ms]
  (if-not (.tryAcquire ^Semaphore worker-permits)
    {:status :read-busy}
    (let [fut       (CompletableFuture.)
          cancelled (volatile! false)
          started?  (volatile! false)
          run       (fn []
                      (try
                        (.complete fut (hash-under-root root segs (fn [] @cancelled)))
                        (catch Throwable _ (.complete fut {:status :unreadable}))
                        (finally (.release ^Semaphore worker-permits))))]
      (try
        (doto (Thread. ^Runnable run (str "artifact-hash-" (swap! worker-seq inc)))
          (.setDaemon true)
          (.start))
        (vreset! started? true)
        (catch Throwable _ (.release ^Semaphore worker-permits)))
      (if-not @started?
        {:status :unreadable}
        (try (.get fut (long deadline-ms) TimeUnit/MILLISECONDS)
             (catch TimeoutException _ (vreset! cancelled true) {:status :read-timeout})
             (catch Throwable _ {:status :unreadable}))))))

(defn- hash-file*
  "The hash-file answer for PATH below ROOT on the local file system."
  [root path deadline-ms]
  (if-let [segs (relative-segments root path)]
    (hash-with-deadline root segs deadline-ms)
    {:status :outside-root}))

(def max-scan-entries
  "Most directory entries (files, links, others, directories) one `scan-dir`
   visits. A walk that meets one more stops and answers :truncated? true; reap
   then names no debris."
  50000)

(def max-scan-depth
  "Deepest directory level below the lane directory one `scan-dir` opens. A
   directory deeper than this is not opened and is reported under :errors, so
   the lane is suspect and the walk holds a bounded number of handles."
  64)

(defn- handle-key
  "The fileKey of the directory open as handle D, read through the handle
   itself (never by path); nil when it cannot be read."
  [^SecureDirectoryStream d]
  (try (.fileKey (.readAttributes ^BasicFileAttributeView
                                  (.getFileAttributeView d BasicFileAttributeView)))
       (catch Exception _ nil)))

(defn- entry-attrs
  "attrs-of for the walk: an entry whose attributes cannot be read (gone,
   permission denied, any I/O error) is nil."
  ^BasicFileAttributes [^SecureDirectoryStream d ^Path sp]
  (try (attrs-of d sp) (catch java.io.IOException _ nil)))

(defn- child-keys
  "{name fileKey} of the DIRECT children of the directory at P, read by their
   LEXICAL path NOFOLLOW, at most MAX-ENTRIES names; nil when the directory
   cannot be listed. A child whose attributes cannot be read keeps a nil
   fileKey, which still differs from a key read before."
  [^Path p max-entries]
  (try
    (with-open [d (Files/newDirectoryStream p)]
      (loop [m {}, it (.iterator ^java.nio.file.DirectoryStream d)]
        (if (and (.hasNext it) (< (count m) max-entries))
          (let [^Path nm (.getFileName (.next it))
                a (try (Files/readAttributes (.resolve p nm) BasicFileAttributes
                                             ^"[Ljava.nio.file.LinkOption;" nofollow)
                       (catch Exception _ nil))]
            (recur (assoc m (str nm) (some-> a .fileKey)) it))
          m)))
    (catch Exception _ nil)))

(defn- scan*
  "Walk DIR through directory HANDLES and report every entry by its LEXICAL
   path (DIR plus the names walked; no path is resolved through the file
   system). The lane directory is opened once as a SecureDirectoryStream and
   its fileKey, read by path NOFOLLOW before the open, must equal the one read
   through the handle after it. Every entry is then read NOFOLLOW through its
   parent's handle and every subdirectory is opened NOFOLLOW through the same
   handle, its own fileKey checked against the one just read by name, so a
   directory swapped for a link during the walk fails to open (an error, never
   followed) and every entry listed is really inside the handle that was
   opened.

   A symbolic link is listed under :symlinks and never descended; a FIFO,
   device or socket under :others; an entry that cannot be read, a directory
   that cannot be opened, changed identity or lies deeper than
   `max-scan-depth`, and a directory whose listing failed, under :errors. A
   regular file or directory whose fileKey was already met (a hard link, or a
   directory met twice through a rename during the walk) is not listed again:
   its path goes to :aliases. Every regular file's link count is read by its
   lexical path NOFOLLOW (one `unix:fileKey,nlink` read; a fileKey that
   differs from the handle's is an error): a count above 1 puts the path
   under :hardlinks as well, because its other name may lie in another lane
   or outside the artifacts root, where this walk never meets it. A directory
   is never checked (it always has more than one link). At most MAX-ENTRIES
   entries are counted, an entry that errors included: one more ends the walk
   with :truncated? true.

   The fileKey of every DIRECT child is read through the lane's own handle
   before the walk and again after it, bounded by MAX-ENTRIES: a child that
   appeared, vanished or changed identity meanwhile answers
   :children-changed? true, so an ancestor moved, or a parent swapped for a
   link to a directory of the same content, is suspicious instead of silently
   trusted.

   {:status :unsupported-fs} when the file system offers no
   SecureDirectoryStream or no `unix` attribute view; {:status :scan-failed} when the lane directory's
   identity changed across the open. OPTS (test seam): :before-open, a fn of
   the lexical path called for each directory after its attributes were read
   and before it is opened. Every handle is closed on every path."
  ([dir max-entries] (scan* dir max-entries {}))
  ([^String dir max-entries {:keys [before-open] :or {before-open (fn [_] nil)}}]
   (let [p (.normalize (->path dir))]
     (cond
       (not (Files/exists p nofollow)) {:status :missing}
       (Files/isSymbolicLink p)        {:status :symlink-root}
       (not (Files/isDirectory p nofollow)) {:status :missing}
       :else
       (let [root   (.toRealPath p follow)
             a0     (Files/readAttributes p BasicFileAttributes ^"[Ljava.nio.file.LinkOption;" nofollow)
             k0     (when (.isDirectory a0) (.fileKey a0))]
         (with-open [ds (Files/newDirectoryStream p)]
           (cond
             (not (instance? SecureDirectoryStream ds)) {:status :unsupported-fs}
             (not (unix-view? p))                       {:status :unsupported-fs}
             (let [k1 (handle-key ds)] (or (nil? k0) (nil? k1) (not= k0 k1))) {:status :scan-failed}
             :else
             (let [before  (child-keys p max-entries)
                   files   (atom [])
                   links   (atom [])
                   others  (atom [])
                   errs    (atom [])
                   aliases (atom [])
                   hlinks  (atom [])
                   met     (atom #{k0})
                   seen    (atom 0)
                   cut     (atom false)
                   tick!   (fn [] (if (> (swap! seen inc) max-entries)
                                    (do (reset! cut true) false)
                                    true))
                   err!    (fn [x] (swap! errs conj (str x)))
                   known?  (fn [k] (contains? @met k))
                   mark!   (fn [k] (swap! met conj k))]
               (letfn [(walk [^SecureDirectoryStream d ^Path lex depth]
                         (try
                           (let [it (.iterator d)]
                             (loop []
                               (when (and (not @cut) (.hasNext it))
                                 (let [name  (.getFileName ^Path (.next it))
                                       child (.resolve lex (str name))]
                                   (when (tick!)
                                     (visit d name child depth))
                                   (recur)))))
                           (catch java.io.IOException _ (err! lex))
                           (catch java.nio.file.DirectoryIteratorException _ (err! lex))))
                       (visit [^SecureDirectoryStream d ^Path name ^Path child depth]
                         (let [a (entry-attrs d name)
                               k (some-> a .fileKey)]
                           (cond
                             (nil? a)             (err! child)
                             (.isSymbolicLink a)  (swap! links conj (str child))
                             (.isRegularFile a)   (let [lc (when k (link-count child))]
                                                    (cond (nil? k)   (err! child)
                                                          (or (nil? lc) (not= k (:key lc))) (err! child)
                                                          :else
                                                          (do (when (> (:nlink lc) 1) (swap! hlinks conj (str child)))
                                                              (if (known? k)
                                                                (swap! aliases conj (str child))
                                                                (do (mark! k) (swap! files conj (str child)))))))
                             (.isDirectory a)     (cond (nil? k)   (err! child)
                                                        (known? k) (swap! aliases conj (str child))
                                                        (> (inc depth) max-scan-depth) (err! child)
                                                        :else      (open-dir d name child k (inc depth)))
                             :else                (swap! others conj (str child)))))
                       (open-dir [^SecureDirectoryStream d ^Path name ^Path child k depth]
                         (before-open (str child))
                         (let [nd (descend d name)]
                           (if (map? nd)
                             (err! child)
                             (with-open [^SecureDirectoryStream nd nd]
                               (if (= k (handle-key nd))
                                 (do (mark! k) (walk nd child depth))
                                 (err! child))))))]
                 (walk ds p 0))
               {:status :ok :root (str root)
                :files (vec (sort @files)) :symlinks (vec (sort @links))
                :others (vec (sort @others)) :errors (vec (sort (distinct @errs)))
                :aliases (vec (sort @aliases))
                :hardlinks (vec (sort @hlinks))
                :truncated? @cut
                :children-changed? (let [after (child-keys p max-entries)]
                                     (boolean (and before after (not= before after))))}))))))))

(defrecord LocalFs [deadline-ms]
  IArtifactFs
  (stat [_ path]
    (try
      (let [p      (.normalize (->path path))
            exists (Files/exists p nofollow)]
        (if-not exists
          {:exists? false :regular? false :symlink? false :bytes 0 :mtime nil
           :real-path nil :normal-path (str p) :mode nil}
          (let [reg (Files/isRegularFile p nofollow)]
            {:exists?     true
             :regular?    reg
             :symlink?    (any-link? p)
             :bytes       (if reg (Files/size p) 0)
             :mtime       (str (Files/getLastModifiedTime p nofollow))
             :real-path   (str (.toRealPath p follow))
             :normal-path (str p)
             :mode        (mode-string p)})))
      (catch Exception _
        {:exists? false :regular? false :symlink? false :bytes 0 :mtime nil
         :real-path nil :normal-path nil :mode nil})))
  (hash-file [_ root path]
    (try (hash-file* root path (or deadline-ms read-deadline-ms))
         (catch Throwable _ {:status :unreadable})))
  (canonical [_ path]
    (try (str (canonical-path (->path path))) (catch Exception _ nil)))
  (find-project-root [_ dir]
    (try
      (loop [q (some-> dir ->path .normalize (.toRealPath follow))]
        (cond
          (nil? q) nil
          (or (Files/exists (.resolve q ".hive-project.edn") nofollow)
              (Files/exists (.resolve q ".git") nofollow)) (str q)
          :else (recur (.getParent q))))
      (catch Exception _ nil)))
  (project-id [_ root]
    (try
      (let [f  (io/file (str root) ".hive-project.edn")
            v  (when (.isFile f) (edn/read-string (slurp f)))
            id (when (map? v) (:project-id v))]
        (when (and (string? id) (not (str/blank? id))) id))
      (catch Exception _ nil)))
  (scan-dir [_ dir]
    (try (scan* dir max-scan-entries)
         (catch Exception _ {:status :scan-failed}))))

(defn local-fs
  "The live file system port. DEADLINE-MS (default `read-deadline-ms`) bounds
   one hash-file."
  ([] (local-fs read-deadline-ms))
  ([deadline-ms] (->LocalFs deadline-ms)))

(def FsPort
  "A value satisfying IArtifactFs."
  [:fn {:error/message "should satisfy hive-knowledge.artifacts.fs-port/IArtifactFs"}
   #(satisfies? IArtifactFs %)])

(m/=> local-fs [:=> [:cat] FsPort])
