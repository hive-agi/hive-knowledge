;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.artifacts.core
  "Promote: the decisions of the `memory artifact` verbs, over values only.

   No file system, no memory store, no clock: a verb's boundary reads bytes,
   hashes, stats and the stored rows, hands them here as data, and gets back
   what to write and what to answer. Decisions:

     check-id       is this lane or card id a safe single path segment?
     check-path     may this path be registered? ({:ok ..} | {:refused ..})
     candidate      the ArtifactRecord a register call describes
     entry          the memory entry that stores a record
     parse-record   the record back out of a stored entry
     exact-lane     the stored rows that carry exactly the lane tag
     same-record    the stored row that already holds this sha and path
     verify-row     :ok | :drifted | :missing | :unreadable for one record
     reap-report    which files of a lane directory are debris CANDIDATES

   Nothing here deletes anything, and no verb of this lane does: a deleting
   verb is a separate, later card that needs the operator's approval."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [malli.core :as m]))

(def default-duration
  "Retention of a record when the caller names none. The host's own default
   for an add without a duration is `long`, whatever the type definition says,
   so the verb always passes one explicitly."
  "medium")

(def durations #{"ephemeral" "short" "medium" "long" "permanent"})

(def entry-type "The memory type of a registry row." "artifact")

(def id-re
  "A lane or card id: one path segment, whole string."
  #"^[A-Za-z0-9][A-Za-z0-9._-]{0,127}$")

(defn check-id
  "nil when V is a valid WHAT (\"lane\" or \"card\") id; else the refusal."
  [what v]
  (when-not (and (string? v) (re-matches id-re v))
    {:refused :invalid-id
     :reason  (str what " id " (pr-str v) " is not a single safe segment")
     :fix     (str what " must match ^[A-Za-z0-9][A-Za-z0-9._-]{0,127}$ "
                   "(no \"/\", no \".\" or \"..\", not empty, not longer than 128)")}))

(defn artifacts-root
  "The only directory artifacts may live under for PROJECT-ROOT."
  [project-root]
  (str (str/replace (str project-root) #"/+$" "") "/.hive/artifacts"))

(defn lane-dir
  "The one directory of LANE: <project root>/.hive/artifacts/<lane>. The only
   root any verb reads; there is no root= parameter."
  [project-root lane]
  (str (artifacts-root project-root) "/" lane))

(defn under?
  "True when PATH lies strictly inside directory ROOT (textually)."
  [root path]
  (and (string? path) (str/starts-with? path (str root "/"))))

(def max-bytes
  "Largest file a verb will hash: a bigger one is answered :too-large from its
   stat alone, so one huge file cannot hold the serving JVM."
  (* 256 1024 1024))

(defn normalize-path
  "PATH with `.`, `..` and repeated slashes folded away, textually: no file
   system is touched. nil when PATH is not a string, is blank or not absolute,
   or cannot be a path at all."
  [path]
  (when (and (string? path) (str/starts-with? path "/"))
    (try (str (.normalize (java.nio.file.Paths/get ^String path (make-array String 0))))
         (catch Exception _ nil))))

(defn path-verdict
  "The textual gate every verb passes a RECORD's path through BEFORE any file
   system call. {:ok normalized-path} when the path is absolute and, once
   normalised, lies inside <PROJECT-ROOT>/.hive/artifacts/; else
   {:status :unparsed} (missing, blank, relative: the record names no usable
   path) or {:status :outside-root}. Pure: it never looks at the disk."
  [project-root path]
  (let [norm (normalize-path path)]
    (cond
      (nil? norm)                                 {:status :unparsed}
      (not (under? (artifacts-root project-root) norm)) {:status :outside-root}
      :else                                       {:ok norm})))

;; =============================================================================
;; Path policy
;; =============================================================================

(defn check-path
  "Whether PATH may be registered for LANE under PROJECT-ROOT, given STAT (the
   fs port's answer for it). {:ok normal-path} or {:refused reason :fix hint}:
   each refusal names the fix. The file must sit under <lane dir>/ itself."
  [project-root lane path stat]
  (let [root (artifacts-root project-root)
        ldir (lane-dir project-root lane)
        norm (:normal-path stat path)]
    (cond
      (or (not (string? path)) (str/blank? path))
      {:refused :path-missing
       :reason  "no path was given"
       :fix     "pass path=<absolute file under <project root>/.hive/artifacts/<lane>/>"}

      (not (str/starts-with? path "/"))
      {:refused :path-not-absolute
       :reason  (str "path is not absolute: " path)
       :fix     (str "pass the absolute path, e.g. " ldir "/<file>")}

      (or (str/includes? path "/../") (str/ends-with? path "/..")
          (not (under? root norm)))
      {:refused :outside-artifacts-root
       :reason  (str path " is outside " root)
       :fix     (str "move the file under " ldir "/ (not .artifacts/), then register it")}

      (not (under? ldir norm))
      {:refused :lane-dir-mismatch
       :reason  (str path " is not inside the directory of lane " lane " (" ldir ")")
       :fix     (str "register it under the lane whose directory holds it, or move it to " ldir "/")}

      (not (:exists? stat))
      {:refused :file-missing
       :reason  (str "no file at " path)
       :fix     "write the file first, then register it; a record never names a file that is not there"}

      (:symlink? stat)
      {:refused :symlink
       :reason  (str path " is, or sits under, a symbolic link")
       :fix     "register the real file: copy it under .hive/artifacts/<lane>/ instead of linking it"}

      (not (:regular? stat))
      {:refused :not-a-regular-file
       :reason  (str path " is not a regular file")
       :fix     "register one file at a time; archive a directory first if it must be kept"}

      :else {:ok norm})))

(defn sensitive-mode-error
  "nil when MODE is acceptable for a sensitive file (600 or 400), else the
   refusal naming the chmod."
  [path mode]
  (when-not (contains? #{"600" "400" "0600" "0400"} mode)
    {:refused :sensitive-mode
     :reason  (str path " is marked sensitive but its mode is " (pr-str mode))
     :fix     (str "chmod 600 " path " and register it again")}))

;; =============================================================================
;; Record
;; =============================================================================

(defn- blank->nil [s] (when-not (str/blank? (some-> s str)) (str/trim (str s))))

(defn truthy?
  "Whether a sensitive flag is set. Lenient on purpose: a wrongly set flag
   only adds protection."
  [v]
  (contains? #{true "true" "yes" "1"} v))

(defn candidate
  "The ArtifactRecord map (qualified keys, not yet validated) that PARAMS
   describe. NORMAL-PATH, SHA and STAT come from the boundary, AT-ISO is the
   clock's instant as ISO text. Unset optional fields are absent."
  [{:keys [lane kind card run sensitive duration]} normal-path sha stat at-iso]
  (let [kind* (some-> (blank->nil kind) (str/replace #"^:" "") str/lower-case keyword)
        dur   (blank->nil duration)]
    (cond-> {:artifact/path   normal-path
             :artifact/kind   kind*
             :artifact/sha256 sha
             :artifact/bytes  (:bytes stat 0)
             :artifact/at     at-iso
             :lane/id         (blank->nil lane)}
      (blank->nil card)   (assoc :card/id (blank->nil card))
      (blank->nil run)    (assoc :run/id (blank->nil run))
      (:mode stat)        (assoc :artifact/mode (:mode stat))
      dur                 (assoc :artifact/retention (keyword dur))
      (truthy? sensitive) (assoc :artifact/sensitive? true))))

(defn duration-of
  "The memory duration a register call writes: the caller's, else medium."
  [{:keys [duration]}]
  (or (blank->nil duration) default-duration))

(def duration-days
  "Days a duration keeps a record; nil = never expires. Same table as the
   host's hive-mcp.tools.memory.duration, restated so no host is needed."
  {"ephemeral" 1 "short" 7 "medium" 30 "long" 90 "permanent" nil})

(defn expires-at
  "ISO instant DURATION after NOW-ISO, or nil for permanent / unparsable."
  [now-iso duration]
  (when-let [days (get duration-days duration)]
    (try (str (.plus (java.time.Instant/parse (str now-iso))
                     (java.time.Duration/ofDays days)))
         (catch Exception _ nil))))

(defn entry
  "The memory entry that stores RECORD: type artifact, TAGS beside it, the
   record as EDN content (path, sha, size, mode: never file bytes), an explicit
   DURATION (never left to the host). EXTRA may carry :project-id and :expires,
   stamped only when present (the raw store port does not stamp them)."
  ([record tags duration] (entry record tags duration nil))
  ([record tags duration extra]
   (cond-> {:type     entry-type
            :content  (pr-str record)
            :tags     (vec tags)
            :duration duration}
     (not (str/blank? (str (:project-id extra)))) (assoc :project-id (:project-id extra))
     (not (str/blank? (str (:expires extra))))    (assoc :expires (:expires extra)))))

(defn parse-record
  "The record map stored in memory ENTRY, or nil when the content is not an
   EDN map. Never throws."
  [entry]
  (try
    (let [v (edn/read-string (str (:content entry)))]
      (when (map? v) v))
    (catch Exception _ nil)))

(defn lane-tag [lane] (str "lane:" lane))

(defn exact-lane
  "The ROWS that carry exactly the tag lane:<LANE>. A backend may match tags by
   substring; only an exact tag counts as the lane."
  [rows lane]
  (let [t (lane-tag lane)]
    (vec (filter #(some #{t} (map str (:tags %))) rows))))

(defn same-record
  "The stored ENTRY (of ENTRIES) already holding this sha256 and path."
  [entries sha path]
  (first (filter (fn [e]
                   (let [r (parse-record e)]
                     (and (= sha (:artifact/sha256 r))
                          (= path (:artifact/path r)))))
                 entries)))

;; =============================================================================
;; Verify, list, reap
;; =============================================================================

(defn verify-row
  "One record's drift verdict. STAT and SHA are what the fs port found now.
   {:id :path :status :ok|:drifted|:missing|:unreadable :expected :actual}.
   A file that exists but cannot be hashed is :unreadable, not :drifted."
  [id record stat sha]
  (let [expected (:artifact/sha256 record)
        path     (:artifact/path record)
        base     {:id id :path path :expected expected}]
    (cond
      (not (:exists? stat)) (assoc base :status :missing :actual nil)
      (nil? sha)            (assoc base :status :unreadable :actual nil)
      (= sha expected)      (assoc base :status :ok :actual sha)
      :else                 (assoc base :status :drifted :actual sha))))

(defn readability
  "Whether the file STAT describes may be hashed: nil when it may, else the
   status that says why not, decided from the stat alone (nothing is opened):
   :missing, :outside-root (its REAL path, symlinks resolved, is not inside
   the artifacts root of PROJECT-ROOT), :symlink (the path or a parent is a
   link), :not-regular-file (directory, device, FIFO, socket) or :too-large
   (over MAX-BYTES). A stat that carries no real path of an existing file is
   :outside-root: an unresolvable path is never trusted."
  ([project-root stat] (readability project-root stat max-bytes))
  ([project-root stat max]
   (cond
     (not (:exists? stat))                                   :missing
     (not (under? (artifacts-root project-root) (:real-path stat))) :outside-root
     (:symlink? stat)                                        :symlink
     (not (:regular? stat))                                  :not-regular-file
     (> (:bytes stat 0) max)                                 :too-large)))

(defn refused-row
  "The verify row of a record whose path was refused before any read (STATUS
   from path-verdict or readability). Nothing was stat'ed or hashed for it,
   except :missing, which is a stat of a path inside the artifacts root."
  [id record status]
  {:id id :path (:artifact/path record) :expected (:artifact/sha256 record)
   :status status :actual nil})

(defn summarize
  "Counts of each :status in ROWS. The four verdicts of a readable record are
   always present; a record whose path was refused before any read adds its
   own status (:outside-root :unparsed :symlink :not-regular-file :too-large)."
  [rows]
  (merge {:ok 0 :drifted 0 :missing 0 :unreadable 0
          :outside-root 0 :unparsed 0 :symlink 0 :not-regular-file 0 :too-large 0
          :hardlinked 0}
         (frequencies (map :status rows))))

(defn list-row
  "One list row from stored ENTRY, whether its file is :present? (true/false,
   or nil when the path was refused and never looked at), the STATUS that
   refused it (nil when it was looked at), and whether the record is
   :misfiled? (its path is outside LANE-DIR)."
  ([entry present? lane-dir] (list-row entry present? lane-dir nil))
  ([entry present? lane-dir status]
   (let [r (parse-record entry)]
     (cond-> {:id        (:id entry)
              :path      (:artifact/path r)
              :kind      (:artifact/kind r)
              :sha12     (some-> (:artifact/sha256 r) str (subs 0 (min 12 (count (str (:artifact/sha256 r))))))
              :bytes     (:artifact/bytes r)
              :at        (:artifact/at r)
              :lane      (:lane/id r)
              :card      (:card/id r)
              :present?  (when (some? present?) (boolean present?))
              :misfiled? (not (under? lane-dir (:artifact/path r)))}
       status (assoc :path-status status)))))

(defn lexical-segments
  "The path segments of PATH, split on `/`, or nil. PATH must be an absolute
   string and every segment a plain name: no empty (a doubled or trailing
   slash), `.` or `..` segment and no NUL. Pure text: no file system call."
  [path]
  (when (and (string? path) (str/starts-with? path "/"))
    (let [segs (str/split (subs path 1) #"/" -1)]
      (when (every? #(and (seq %) (not= "." %) (not= ".." %) (not (str/includes? % "\u0000")))
                    segs)
        (vec segs)))))

(defn path-key
  "How PATH sits below the artifacts directory ROOT, LEXICALLY: {:key \"lane/a/b\"}
   (the segments below ROOT joined by `/`), {:outside? true} for a well-formed
   absolute path that is not below ROOT (it can name no scanned file), or
   {:unkeyable? true} for anything else (nil, blank, relative, NUL, or a path
   that leaves an empty, `.` or `..` segment once folded: the record may still
   name a file under another spelling). PATH is first folded textually
   (`normalize-path`), so `lane/./a` and `lane//a` share a key; folding can
   only make a record claim a file, never release one. Pure: no `toRealPath`,
   no canonicalisation, no existence check, so a symbolic link is never
   resolved and nothing can change between a scan and the decision made with
   these keys."
  [root path]
  (let [rs (lexical-segments (normalize-path root))
        ps (lexical-segments (normalize-path path))
        n  (count rs)]
    (cond
      (nil? ps) {:unkeyable? true}
      (and rs (> (count ps) n) (= rs (subvec ps 0 n))) {:key (str/join "/" (subvec ps n))}
      :else {:outside? true})))

(def max-reply-paths
  "Most paths one reap reply lists under ANY list a hostile or huge lane can
   grow without bound (:debris, :drifted, :hardlinks, :unverified,
   :symlink-skipped, :scan-errors, :missing-records); the exact count is
   always beside it, under the same key with a `-count` suffix."
  200)

(defn- capped
  "[the first `max-reply-paths` of XS, the exact count of XS]."
  [xs]
  [(vec (take max-reply-paths xs)) (count xs)])

(defn reap-report
  "Report-only classification of the files of one lane directory, a PURE set
   comparison on LEXICAL keys (`path-key`). It makes no file system call, so
   nothing can change between the scan and the decision. It names candidates
   and decides nothing about them.

   M carries:
   :root        the artifacts directory; every key is relative to it.
   :lane-dir    the lane directory that was scanned.   :lane  the lane id.
   :files       the regular files the scan listed (lexical paths).
   :symlinks    the symbolic links the scan met (never descended).
   :others      the non-regular entries the scan met (FIFO, device, socket).
   :aliases     the files or directories the scan met a second time by
                identity (a hard link, or a directory renamed during the walk):
                the same bytes under another lexical name.
   :hardlinks   the regular files whose link count is above 1: a name of the
                same inode may lie in another lane or outside the artifacts
                root, where the scan never met it.
   :scan-errors the paths the scan could not read, open or trust (reason
                :scan-errors; :unreadable-records is for unreadable RECORDS).
   :truncated?  the scan stopped at its entry cap.
   :records     [{:id :path :lane :sha :key | :unkeyable? | :outside?}] of EVERY
                artifact record of ANY lane, each with its `path-key` answer.
   :file-shas   {file path -> sha256 now} for the files some record names.
   :doubt       {:filtered? bool :unparsed n :lane-changed? bool}: whether the
                store may have hidden rows from this caller, how many artifact
                rows could not be read as a record at all, and whether a direct
                child of the lane changed identity or appeared or vanished
                during the walk (a moved ancestor, a parent swapped for a link
                to a like directory: the lexical names may be stale).

   A file is :keep when a record's key is the file's key and the sha matches;
   a key match with another sha (or a hash that did not finish) is :drifted:
   kept, never debris. A file is :debris only when NO record's key is its key
   AND the lane is not :store-suspect. The lane is :store-suspect, and every
   unnamed file :unverified, when ANY of: the store may hide rows; a row is
   unreadable; a record has no key (:unkeyed-records: it may name a file under
   another spelling, so the conservative reading is doubt, not silence); the
   scan met a symlink or a non-regular entry in the lane (:symlink-in-lane);
   the scan met a file or directory a second time by identity (:alias-in-lane:
   an unnamed path may be a recorded file under another name); a regular file
   in the lane has a link count above 1 (:hardlink-in-lane: its other name may
   be a recorded file of another lane or a file outside the artifacts root,
   which the scan never meets; the paths are under :hardlinks, at most
   `max-reply-paths`, with :hardlink-count); a record whose
   path lies in this lane directory names a file the scan did not list as a
   regular file (:record-file-missing, ids under :missing-records: an unnamed
   file may be that recorded file under another name, e.g. mid-rename); the scan hit its cap (:scan-truncated); a direct child of the lane changed
   identity or appeared or vanished during the walk
   (:lane-changed-during-scan: an ancestor may have moved, leaving the
   lexical names stale); a scanned file has no key; the lane holds files and
   no record inside it.
   Every list a huge lane can grow without bound is capped at
   `max-reply-paths`; the exact count of the whole list is always beside it
   under the same key with a `-count` suffix.

   {:keep [..] :drifted [{:path :ids :expected :actual}] :drifted-count n
    :debris [..] :debris-count n :unverified [..] :unverified-count n
    :misfiled [{:id :path}] :unkeyed [{:id :path}]
    :symlink-skipped [..] :symlink-skipped-count n
    :scan-errors [..] :scan-errors-count n
    :store-suspect? bool :suspect-reasons [..]
    :missing-records [record ids] :missing-records-count n
    :hardlinks [..] :hardlink-count n}."
  [{:keys [root lane-dir lane files symlinks others aliases hardlinks scan-errors truncated? records file-shas doubt]}]
  (let [fkey     (fn [f] (:key (path-key root f)))
        lprefix  (str (:key (path-key root lane-dir)) "/")
        by-key   (group-by :key (filter :key records))
        unkeyed  (vec (for [r records :when (:unkeyable? r)] (select-keys r [:id :path])))
        inside?  (fn [r] (boolean (some-> (:key r) (str/starts-with? lprefix))))
        misfiled (vec (for [r records
                            :when (and (= lane (:lane r)) (not (inside? r)))]
                        (select-keys r [:id :path])))
        verdict  (fn [f]
                   (let [rs (get by-key (fkey f))]
                     (cond
                       (empty? rs) :unnamed
                       (some #(and (:sha %) (= (:sha %) (get file-shas f))) rs) :keep
                       :else :drifted)))
        verdicts (into {} (map (fn [f] [f (verdict f)])) files)
        listed   (set (keep fkey files))
        gone     (vec (for [r records
                            :when (and (inside? r) (not (contains? listed (:key r))))]
                        (:id r)))
        reasons  (cond-> []
                   (:filtered? doubt)                 (conj :store-may-hide-rows)
                   (pos? (:unparsed doubt 0))         (conj :unreadable-records)
                   (seq unkeyed)                      (conj :unkeyed-records)
                   (or (seq symlinks) (seq others))   (conj :symlink-in-lane)
                   (seq aliases)                      (conj :alias-in-lane)
                   (seq hardlinks)                    (conj :hardlink-in-lane)
                   (seq scan-errors)                  (conj :scan-errors)
                   truncated?                         (conj :scan-truncated)
                   (:lane-changed? doubt)             (conj :lane-changed-during-scan)
                   (seq gone)                         (conj :record-file-missing)
                   (some (complement fkey) files)     (conj :unkeyable-file)
                   (and (not-any? inside? records) (seq files)) (conj :no-record-inside-lane))
        suspect? (boolean (seq reasons))
        unnamed  (filterv #(= :unnamed (verdicts %)) files)
        drift    (vec (for [f files :when (= :drifted (verdicts f))]
                        {:path     f
                         :ids      (vec (keep :id (get by-key (fkey f))))
                         :expected (some-> (get by-key (fkey f)) first :sha)
                         :actual   (get file-shas f)}))
        [debris debris-n] (capped (if suspect? [] unnamed))
        [unver unver-n]   (capped (if suspect? unnamed []))
        [drift* drift-n]  (capped drift)
        [errs errs-n]     (capped scan-errors)
        [skip* skip-n]    (capped (vec (concat symlinks others)))
        [gone* gone-n]    (capped (if suspect? gone []))]
    {:keep             (filterv #(= :keep (verdicts %)) files)
     :drifted          drift*
     :drifted-count    drift-n
     :debris           debris
     :debris-count     debris-n
     :unverified       unver
     :unverified-count unver-n
     :misfiled         misfiled
     :unkeyed          unkeyed
     :symlink-skipped  skip*
     :symlink-skipped-count skip-n
     :scan-errors      errs
     :scan-errors-count errs-n
     :store-suspect?   suspect?
     :suspect-reasons  reasons
     :missing-records  gone*
     :missing-records-count gone-n
     :hardlinks        (vec (take max-reply-paths (sort hardlinks)))
     :hardlink-count   (count hardlinks)}))


(defn scan-failure-reason
  "The suspect reason of a lane whose scan did not answer :ok with STATUS
   (:scan-failed or :unsupported-fs): no file was judged, nothing is debris."
  [status]
  (case status
    :unsupported-fs :scan-unsupported-fs
    :scan-failed))

(def Stat
  [:map [:exists? :boolean] [:regular? {:optional true} :boolean]
   [:symlink? {:optional true} :boolean] [:normal-path {:optional true} [:maybe :string]]])

(m/=> check-id [:=> [:cat :string :any] [:maybe :map]])
(m/=> check-path [:=> [:cat :string :string :any Stat] :map])
(m/=> candidate [:=> [:cat :map :string :string :map :string] :map])
(m/=> duration-of [:=> [:cat :map] :string])
(m/=> entry [:function
             [:=> [:cat :map [:sequential :string] :string] :map]
             [:=> [:cat :map [:sequential :string] :string [:maybe :map]] :map]])
(m/=> reap-report [:=> [:cat [:map [:root :string] [:lane-dir :string] [:lane :string]
                              [:files [:sequential :string]] [:records [:sequential :map]]
                              [:file-shas [:map-of :string :any]] [:doubt :map]]]
                   [:map [:keep [:vector :string]] [:debris [:vector :string]]
                    [:drifted [:vector :map]] [:unverified [:vector :string]]
                    [:store-suspect? :boolean]]])
