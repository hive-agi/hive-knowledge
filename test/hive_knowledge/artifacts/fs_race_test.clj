;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.artifacts.fs-race-test
  "The real LocalFs `hash-file` against a writer racing it: a parent swapped
   for a link, a leaf swapped for a FIFO, a file that grows past the cap, hostile
   record paths, the worker cap. Temp dirs under the JVM temp directory only,
   all removed by the test; a FIFO is always unblocked (its write end opened)
   before it is removed. No source namespace deletes, moves or writes."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-knowledge.artifacts.core :as core]
            [hive-knowledge.artifacts.fs-port :as fsp]
            [hive-knowledge.artifacts.stubs :as s]
            [hive-knowledge.artifacts.verbs :as verbs]
            [hive-spi.memory.ports :as ports])
  (:import (java.nio.file Files LinkOption Path StandardCopyOption)
           (java.nio.file.attribute BasicFileAttributes FileAttribute)
           (java.security MessageDigest)))

(def ^:private no-attrs (make-array FileAttribute 0))
(def ^:private nofollow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
(def ^:private made-dirs (atom []))

(defn- tmp ^Path []
  (let [d (.toRealPath (Files/createTempDirectory "artifacts-race" no-attrs)
                       (make-array LinkOption 0))]
    (swap! made-dirs conj d)
    d))

(defn- rm-tree! [^Path d]
  (when (Files/exists d nofollow)
    (Files/walkFileTree d (proxy [java.nio.file.SimpleFileVisitor] []
                            (visitFile [f _] (Files/delete f) java.nio.file.FileVisitResult/CONTINUE)
                            (postVisitDirectory [x _] (Files/delete x) java.nio.file.FileVisitResult/CONTINUE)))))

(use-fixtures :once
  (fn [run]
    (try (run)
         (finally (doseq [d @made-dirs] (try (rm-tree! d) (catch Exception _ nil)))))))

(defn- p ^Path [^Path base & more] (reduce (fn [^Path a b] (.resolve a ^String b)) base more))

(defn- touch! [^Path f content]
  (Files/createDirectories (.getParent f) no-attrs)
  (spit (.toFile f) content)
  f)

(defn- sha-of [^String content]
  (apply str (map #(format "%02x" (bit-and % 0xff))
                  (.digest (MessageDigest/getInstance "SHA-256") (.getBytes content "UTF-8")))))

(defn- project
  "[project-root artifacts-root lane-dir] of a fresh temp project."
  [lane]
  (let [root (tmp)
        art  (p root ".hive" "artifacts")
        ld   (p art lane)]
    (Files/createDirectories (p root ".git") no-attrs)
    (Files/createDirectories ld no-attrs)
    [root art ld]))

(defn- mkfifo! [^Path f]
  (is (zero? (.waitFor (.start (ProcessBuilder. ^java.util.List ["mkfifo" (str f)])))) "mkfifo"))

(defn- unblock-fifo!
  "Open the write end of FIFO so a reader blocked in open(2) returns."
  [^Path f]
  (let [w (future (try (with-open [_ (java.io.FileOutputStream. (.toFile f))] nil)
                       (catch Exception _ nil)))]
    (deref w 5000 nil)))

(defn- await-permits! [n]
  (loop [i 0]
    (when (and (< (fsp/hash-permits-available) n) (< i 100))
      (Thread/sleep 50)
      (recur (inc i)))))

(def ^:private real-attrs-of @#'fsp/attrs-of)

(defn- shaped-attrs
  "BasicFileAttributes of A with the overrides in M ({:size :file-key :regular?});
   a directory is left as it is."
  ^BasicFileAttributes [^BasicFileAttributes a m]
  (if (.isDirectory a)
    a
    (reify BasicFileAttributes
      (lastModifiedTime [_] (.lastModifiedTime a))
      (lastAccessTime [_] (.lastAccessTime a))
      (creationTime [_] (.creationTime a))
      (isRegularFile [_] (get m :regular? true))
      (isDirectory [_] false)
      (isSymbolicLink [_] false)
      (isOther [_] false)
      (size [_] (get m :size (.size a)))
      (fileKey [_] (get m :file-key (.fileKey a))))))

(defn- call-with-attrs
  "Run THUNK with fs-port's private attrs-of replaced by F."
  [f thunk]
  (with-redefs-fn {#'fsp/attrs-of f} thunk))

(defn- hash! [fs art path] (fsp/hash-file fs (str art) (str path)))

(deftest a-symlinked-parent-is-never-read-and-the-outside-sha-never-appears
  (let [fs (fsp/local-fs)
        [_ art ld] (project "lane-a")
        outside (tmp)
        _ (touch! (p outside "secret") "outside-secret")
        _ (Files/createSymbolicLink (p ld "sub") outside no-attrs)
        r (hash! fs art (p ld "sub" "secret"))]
    (is (= :symlink (:status r)))
    (is (nil? (:sha r)))
    (is (not (str/includes? (pr-str r) (sha-of "outside-secret"))))))

(deftest a-symlinked-leaf-a-directory-and-a-missing-file-are-non-reads
  (let [fs (fsp/local-fs)
        [_ art ld] (project "lane-b")
        outside (tmp)
        _ (touch! (p outside "o") "o")
        _ (Files/createSymbolicLink (p ld "lnk") (p outside "o") no-attrs)
        _ (Files/createDirectories (p ld "adir") no-attrs)]
    (is (= :symlink (:status (hash! fs art (p ld "lnk")))))
    (is (= :not-regular-file (:status (hash! fs art (p ld "adir")))))
    (is (= :missing (:status (hash! fs art (p ld "nope")))))
    (is (= :missing (:status (hash! fs art (p ld "nodir" "nope")))))
    (is (= {:status :ok :sha (sha-of "x") :bytes 1}
           (hash! fs art (touch! (p ld "ok") "x"))))))

(deftest hostile-record-paths-are-refused-before-any-io
  (let [fs (fsp/local-fs)
        [_ art ld] (project "lane-c")
        _ (touch! (p ld "ok") "x")]
    (doseq [path [(str ld "/../../../../etc/passwd") (str ld "/./ok") (str ld "//ok") "/etc/passwd"
                  "/dev/zero" "relative/ok" "" (str art) (str art "/") (str ld "/ok/..")
                  (str art "/../x") nil]]
      (is (= :outside-root (:status (fsp/hash-file fs (str art) path))) (pr-str path)))
    (is (= :outside-root (:status (fsp/hash-file fs nil (str ld "/ok")))))))

(deftest a-file-over-the-cap-is-too-large-from-its-stat
  (let [fs (fsp/local-fs)
        [_ art ld] (project "lane-d")
        f (p ld "big")]
    (with-open [raf (java.io.RandomAccessFile. (.toFile f) "rw")]
      (.setLength raf (inc core/max-bytes)))
    (is (= :too-large (:status (hash! fs art f))))))

(deftest a-file-that-grows-past-the-cap-after-the-stat-is-too-large-from-the-read
  (let [fs (fsp/local-fs)
        [_ art ld] (project "lane-e")
        f (p ld "grow")]
    (with-open [raf (java.io.RandomAccessFile. (.toFile f) "rw")]
      (.setLength raf 300000))
    (with-redefs [core/max-bytes 100000]
      (call-with-attrs (fn [d sp] (some-> (real-attrs-of d sp) (shaped-attrs {:size 10})))
                       #(is (= :too-large (:status (hash! fs art f))) "the stat said 10 bytes; the read stopped at the cap")))))

(deftest a-leaf-whose-identity-changes-during-the-read-is-changed-during-read
  (let [fs (fsp/local-fs)
        [_ art ld] (project "lane-f")
        f (touch! (p ld "swap") "content")
        n (atom 0)]
    (call-with-attrs (fn [d sp]
                       (let [a (real-attrs-of d sp)]
                         (if (and a (> (swap! n inc) 1))
                           (shaped-attrs a {:file-key (Object.)})
                           a)))
                     #(is (= :changed-during-read (:status (hash! fs art f)))))))

(defn- fifo-race
  "Run F with the entries named by the LEAF NAMES in LEAVES reported as regular
   files by their attributes (the window of the swap), so the open meets a
   FIFO (or a blocked open). Only those leaves get the matching lexical
   link-count stub; every other path keeps the REAL read, so the FIFO tests
   exercise it for everything they do not race."
  [leaves f]
  (let [real-lc @#'fsp/link-count
        raced?  (fn [^Path p] (contains? leaves (str (.getFileName p))))]
    (with-redefs-fn {#'fsp/link-count (fn [p] (if (raced? p) {:key :k :nlink 1} (real-lc p)))}
      #(call-with-attrs (fn [d sp]
                          (let [a (real-attrs-of d sp)]
                            (if (and a (raced? sp))
                              (shaped-attrs a {:regular? true :size 1 :file-key :k})
                              a)))
                        f))))

(deftest a-leaf-swapped-for-a-fifo-answers-within-the-deadline-and-never-hangs
  (let [fs (fsp/local-fs 300)
        [_ art ld] (project "lane-g")
        fifo (p ld "fifo")
        _ (mkfifo! fifo)
        t0 (System/nanoTime)
        res (fifo-race
             #{"fifo"}
             (fn []
               (try
                 (let [r (deref (future (hash! fs art fifo)) 10000 ::test-timeout)]
                   r)
                 (finally
                   (unblock-fifo! fifo)
                   (await-permits! fsp/max-hash-workers)))))
        ms (/ (- (System/nanoTime) t0) 1e6)]
    (is (= {:status :read-timeout} res))
    (is (< ms 9000))
    (is (= fsp/max-hash-workers (fsp/hash-permits-available)) "the worker ended once the FIFO was unblocked")
    (Files/delete fifo)))

(deftest the-worker-cap-answers-read-busy-without-starting-a-new-worker
  (let [fs (fsp/local-fs 200)
        [_ art ld] (project "lane-h")
        fifos (mapv #(p ld (str "fifo" %)) (range fsp/max-hash-workers))
        _ (doseq [f fifos] (mkfifo! f))
        extra (touch! (p ld "plain") "plain")]
    (await-permits! fsp/max-hash-workers)
    (is (= fsp/max-hash-workers (fsp/hash-permits-available)))
    (fifo-race
     (set (map #(str (.getFileName ^Path %)) fifos))
     (fn []
       (try
         (let [rs (mapv #(deref (future (hash! fs art %)) 10000 ::test-timeout) fifos)]
           (is (= (vec (repeat fsp/max-hash-workers {:status :read-timeout})) rs))
           (is (zero? (fsp/hash-permits-available)) "every slot is held by a blocked worker")
           (is (= {:status :read-busy} (hash! fs art extra)) "the next call starts no worker"))
         (finally
           (doseq [f fifos] (unblock-fifo! f))
           (await-permits! fsp/max-hash-workers)))))
    (is (= fsp/max-hash-workers (fsp/hash-permits-available)))
    (is (= :ok (:status (hash! fs art extra))) "the slots are free again")
    (doseq [f fifos] (Files/delete f))))

(deftest verify-never-reports-the-sha-of-a-file-outside-the-root-when-the-parent-is-swapped
  (let [real (fsp/local-fs)
        [root art ld] (project "lane-i")
        outside (tmp)
        _ (touch! (p outside "secret") "outside-secret")
        _ (touch! (p ld "sub" "secret") "inside-secret")
        target (str (p ld "sub" "secret"))
        swapped (atom false)
        fs (reify fsp/IArtifactFs
             (stat [_ path]
               (let [r (fsp/stat real path)]
                 (when (and (= path target) (compare-and-set! swapped false true))
                   (Files/move (p ld "sub") (p ld "sub.real") (make-array StandardCopyOption 0))
                   (Files/createSymbolicLink (p ld "sub") outside no-attrs))
                 r))
             (hash-file [_ r path] (fsp/hash-file real r path))
             (canonical [_ path] (fsp/canonical real path))
             (find-project-root [_ d] (fsp/find-project-root real d))
             (project-id [_ r] (fsp/project-id real r))
             (scan-dir [_ d] (fsp/scan-dir real d)))
        st (s/store)
        _ (s/put-entry! st "lane-i" target (sha-of "inside-secret"))
        c {:store st :fs fs :project-root (str root) :schema (s/schema-port)
           :now-iso (constantly "2026-11-30T14:00:00Z")}
        r (verbs/verify c {:lane "lane-i"})]
    (is @swapped "the writer won the race")
    (is (not (str/includes? (pr-str r) (sha-of "outside-secret"))) "the outside sha never appears")
    (is (not-any? #{:drifted :ok} (map :status (:rows r))))
    (is (every? #{:symlink :outside-root :missing :not-regular-file :changed-during-read}
                (map :status (:rows r))))))

(defn- reap-ctx
  "A ctx over the real fs (or FS) with a trusted stub store holding one record per [path sha]."
  [fs root lane recs]
  (let [st (s/paged-store {:page 50})]
    (doseq [[path sha] recs] (s/put-entry! st lane path sha))
    {:store st :fs fs :project-root (str root) :schema (s/schema-port)
     :now-iso (constantly "2026-11-30T14:00:00Z")
     :trusted-store? s/trusted-record-store?}))

(deftest b1-a-subdirectory-swapped-for-a-link-after-the-scan-never-turns-a-record-into-debris
  (let [real (fsp/local-fs)
        [root _ ld] (project "lane-x")
        owned (str (p ld "sub" "owned.log"))
        _ (touch! (p ld "sub" "owned.log") "owned")
        calls (atom [])
        swapped (atom false)
        fs (reify fsp/IArtifactFs
             (stat [_ path] (fsp/stat real path))
             (hash-file [_ r path] (fsp/hash-file real r path))
             (canonical [_ path] (swap! calls conj path) (fsp/canonical real path))
             (find-project-root [_ d] (fsp/find-project-root real d))
             (project-id [_ r] (fsp/project-id real r))
             (scan-dir [_ d]
               (let [scan (fsp/scan-dir real d)]
                 ;; the writer wins the race right after the scan, before the decision
                 (when (compare-and-set! swapped false true)
                   (Files/move (p ld "sub") (p ld "sub.real") (make-array StandardCopyOption 0))
                   (Files/createSymbolicLink (p ld "sub") (p ld "sub.real") no-attrs))
                 scan)))
        c (reap-ctx fs root "lane-x" [[owned (sha-of "owned")]])
        r (verbs/reap c {:lane "lane-x"})]
    (is @swapped "the swap happened between the scan and the decision")
    (is (= :report (:status r)))
    (is (not-any? #{owned} (:debris r)) "the recorded file is never debris")
    (is (empty? @calls) "no record path is canonicalised through the live fs")
    (is (= [] (:debris r)))))

(deftest b1-the-reverse-swap-a-link-restored-as-a-directory-is-never-debris-either
  (let [real (fsp/local-fs)
        [root _ ld] (project "lane-y")
        outside (tmp)
        _ (touch! (p ld "sub.real" "owned.log") "owned")
        _ (Files/createSymbolicLink (p ld "sub") (p ld "sub.real") no-attrs)
        owned (str (p ld "sub" "owned.log"))
        fs (reify fsp/IArtifactFs
             (stat [_ path] (fsp/stat real path))
             (hash-file [_ r path] (fsp/hash-file real r path))
             (canonical [_ path] (fsp/canonical real path))
             (find-project-root [_ d] (fsp/find-project-root real d))
             (project-id [_ r] (fsp/project-id real r))
             (scan-dir [_ d] (fsp/scan-dir real d)))
        c (reap-ctx fs root "lane-y" [[owned (sha-of "owned")]])
        r (verbs/reap c {:lane "lane-y"})]
    (is (= [] (:debris r)))
    (is (true? (:store-suspect? r)))
    (is (some #{:symlink-in-lane} (:suspect-why r)))
    (is (= [(str (p ld "sub"))] (:symlink-skipped r)))
    (is (= [(str (p ld "sub.real" "owned.log"))] (:unverified r)) "reached beside a link: unverified, not debris")))

(deftest a-symlink-inside-a-lane-blocks-debris-for-the-whole-lane
  (let [fs (fsp/local-fs)
        [root _ ld] (project "lane-z")
        outside (tmp)
        _ (touch! (p ld "kept.log") "kept")
        _ (touch! (p ld "junk.tmp") "junk")
        _ (Files/createSymbolicLink (p ld "elsewhere") outside no-attrs)
        c (reap-ctx fs root "lane-z" [[(str (p ld "kept.log")) (sha-of "kept")]])
        r (verbs/reap c {:lane "lane-z"})]
    (is (= [] (:debris r)))
    (is (= [(str (p ld "junk.tmp"))] (:unverified r)))
    (is (some #{:symlink-in-lane} (:suspect-why r)))))

(deftest a-scan-that-hits-its-cap-names-no-debris
  (let [fs (fsp/local-fs)
        [root _ ld] (project "lane-c")
        _ (doseq [n ["a" "b" "c" "d"]] (touch! (p ld n) n))
        c (reap-ctx fs root "lane-c" [[(str (p ld "a")) (sha-of "a")]])]
    (with-redefs [fsp/max-scan-entries 2]
      (let [r (verbs/reap c {:lane "lane-c"})]
        (is (true? (:scan-truncated? r)))
        (is (= [] (:debris r)))
        (is (some #{:scan-truncated} (:suspect-why r)))))
    (let [r (verbs/reap c {:lane "lane-c"})]
      (is (false? (:scan-truncated? r)) "under the cap the same lane scans whole")
      (is (= (mapv #(str (p ld %)) ["b" "c" "d"]) (:debris r))))))

(deftest a-record-with-an-unkeyable-path-claims-nothing-and-makes-the-lane-suspect
  (let [fs (fsp/local-fs)
        [root _ ld] (project "lane-u")
        _ (touch! (p ld "a") "a")
        _ (touch! (p ld "b") "b")
        c (reap-ctx fs root "lane-u" [[(str (p ld "a")) (sha-of "a")] ["relative/b" (sha-of "b")]])
        r (verbs/reap c {:lane "lane-u"})]
    (is (= [] (:debris r)) "the conservative reading: doubt, not debris")
    (is (= [(str (p ld "b"))] (:unverified r)))
    (is (some #{:unkeyed-records} (:suspect-why r)))
    (is (= 1 (count (:unkeyed r))))))

(deftest a-truly-unclaimed-file-under-a-trusted-complete-store-is-debris
  (let [fs (fsp/local-fs)
        [root _ ld] (project "lane-d")
        _ (touch! (p ld "sub" "kept.log") "kept")
        _ (touch! (p ld "junk.tmp") "junk")
        c (reap-ctx fs root "lane-d" [[(str (p ld "sub" "kept.log")) (sha-of "kept")]])
        r (verbs/reap c {:lane "lane-d"})]
    (is (= [(str (p ld "junk.tmp"))] (:debris r)))
    (is (= 1 (:keep r)))
    (is (false? (:store-suspect? r)))
    (is (.exists (.toFile (p ld "junk.tmp"))) "report only")))

(deftest the-record-read-asks-for-content-so-a-projecting-store-still-yields-records
  (let [inner (s/paged-store {:page 50})
        seen (atom [])
        f (str "/proj/.hive/artifacts/lane-a/a") junk (str "/proj/.hive/artifacts/lane-a/junk")
        st (reify
             ports/IMemoryStore
             (add-entry! [_ e] (ports/add-entry! inner e)) (get-entry [_ _] nil) (update-entry! [_ _ _] nil)
             (query-entries [_ _] (throw (ex-info "page" {})))
             (store-status [_] {:backend "stub"})
             ports/IMemoryStorePage
             (query-page [_ o]
               (swap! seen conj (:output-fields o))
               ;; a hive-qdrant-like projection: no :content unless it is asked for
               (update (ports/query-page inner o) :rows
                       (fn [rows] (mapv #(if (some #{"content"} (:output-fields o)) % (dissoc % :content)) rows)))))
        c (assoc (s/ctx {f {:sha s/sha-a} junk {:sha s/sha-b}}) :store st :trusted-store? (constantly true))]
    (s/put-entry! inner "lane-a" f s/sha-a)
    (let [r (verbs/reap c {:lane "lane-a"})]
      (is (every? #(some #{"content"} %) @seen))
      (is (= [junk] (:debris r))))))

;; ---------------------------------------------------------------- B6-1: the walk goes through handles

(def ^:private scan-with @#'fsp/scan*)

(defn- seam-fs
  "The real LocalFs whose scan-dir runs `scan*` with the test seam OPTS."
  [real opts]
  (reify fsp/IArtifactFs
    (stat [_ path] (fsp/stat real path))
    (hash-file [_ r path] (fsp/hash-file real r path))
    (canonical [_ path] (fsp/canonical real path))
    (find-project-root [_ d] (fsp/find-project-root real d))
    (project-id [_ r] (fsp/project-id real r))
    (scan-dir [_ d] (scan-with d fsp/max-scan-entries opts))))

(defn- link-swapper
  "A :before-open seam that, the first time the walk is about to open LD/sub,
   moves sub out of the lane (to PARKED) and puts a link to LD/other in its
   place: the swap lands between the attribute read and the open."
  [^Path ld ^Path parked]
  (let [done (atom false)]
    (fn [lexical]
      (when (and (= lexical (str (p ld "sub"))) (compare-and-set! done false true))
        (Files/move (p ld "sub") (p parked "sub") (make-array StandardCopyOption 0))
        (Files/createSymbolicLink (p ld "sub") (p ld "other") no-attrs)))))

(deftest b6-1-a-directory-swapped-for-a-link-during-the-walk-is-never-descended
  (testing "the scan lists nothing below the swapped directory"
    (let [[_ _ ld] (project "lane-w")
          parked (tmp)
          _ (touch! (p ld "sub" "a.log") "a")
          _ (touch! (p ld "other" "x.log") "x")
          scan (scan-with (str ld) fsp/max-scan-entries {:before-open (link-swapper ld parked)})
          sub (str (p ld "sub"))]
      (is (= :ok (:status scan)))
      (is (Files/isSymbolicLink (p ld "sub")) "the swap happened")
      (is (not-any? #(str/starts-with? % (str sub "/")) (:files scan)) "no file below lane/sub")
      (is (some #{sub} (concat (:errors scan) (:symlinks scan))))))
  (testing "reap over the same seam names no debris"
    (let [real (fsp/local-fs)
          [root _ ld] (project "lane-w2")
          parked (tmp)
          _ (touch! (p ld "sub" "a.log") "a")
          _ (touch! (p ld "other" "x.log") "x")
          c (assoc (reap-ctx real root "lane-w2" [[(str (p ld "sub" "a.log")) (sha-of "a")]
                                                  [(str (p ld "other" "x.log")) (sha-of "x")]])
                   :fs (seam-fs real {:before-open (link-swapper ld parked)}))
          r (verbs/reap c {:lane "lane-w2"})]
      (is (= :report (:status r)))
      (is (= [] (:debris r)))
      (is (true? (:store-suspect? r))))))

(deftest b6-1-a-writer-swapping-a-subdirectory-for-a-link-never-makes-an-owned-file-debris
  (let [real (fsp/local-fs)
        [root _ ld] (project "lane-v")
        _ (dotimes [i 50] (touch! (p ld "sub" (str "a" i ".log")) (str "a" i)))
        _ (touch! (p ld "other" "x.log") "x")
        c (reap-ctx real root "lane-v"
                    (conj (mapv (fn [i] [(str (p ld "sub" (str "a" i ".log"))) (sha-of (str "a" i))]) (range 50))
                          [(str (p ld "other" "x.log")) (sha-of "x")]))
        stop (atom false)
        swaps (atom 0)
        none (make-array StandardCopyOption 0)
        writer (future
                 (while (not @stop)
                   (Files/move (p ld "sub") (p ld "sub.bak") none)
                   (Files/createSymbolicLink (p ld "sub") (p ld "other") no-attrs)
                   (Files/delete (p ld "sub"))
                   (Files/move (p ld "sub.bak") (p ld "sub") none)
                   (swap! swaps inc)))
        answers (atom [])
        t-end (+ (System/currentTimeMillis) 3000)]
    (try
      (while (< (System/currentTimeMillis) t-end)
        (swap! answers conj (verbs/reap c {:lane "lane-v"})))
      (finally (reset! stop true) @writer))
    (let [rs @answers
          suspect (count (filter :store-suspect? rs))]
      (println "B6-1 race:" (count rs) "reap answers," suspect "suspect," @swaps "swaps")
      (is (pos? @swaps) "the writer ran")
      (is (< 1 (count rs)) "reap ran more than once")
      (is (every? #(= :report (:status %)) rs))
      (is (every? #(= [] (:debris %)) rs) "no answer names debris")
      (is (= [] (:debris (verbs/reap c {:lane "lane-v"}))) "after the race the lane is clean"))))

(deftest b6-1-a-hard-link-to-an-owned-file-is-an-alias-and-never-debris
  (let [real (fsp/local-fs)
        [root _ ld] (project "lane-h2")
        owned (touch! (p ld "other" "x.log") "x")
        _ (Files/createLink (p ld "y.log") owned)
        scan (fsp/scan-dir real (str ld))
        c (reap-ctx real root "lane-h2" [[(str owned) (sha-of "x")]])
        r (verbs/reap c {:lane "lane-h2"})]
    (is (= 1 (count (:aliases scan))))
    (is (#{(str owned) (str (p ld "y.log"))} (first (:aliases scan))))
    (is (= [] (:debris r)))
    (is (some #{:alias-in-lane} (:suspect-why r)))))

(defn- open-fds []
  (.getOpenFileDescriptorCount
   ^com.sun.management.UnixOperatingSystemMXBean
   (java.lang.management.ManagementFactory/getOperatingSystemMXBean)))

(deftest b6-1-a-tree-deeper-than-the-cap-is-suspect-and-leaks-no-handle
  (let [real (fsp/local-fs)
        [root _ ld] (project "lane-deep")
        _ (touch! (p ld "r.log") "r")
        deep (reduce (fn [^Path a _] (.resolve a "d")) ld (range 70))
        _ (touch! (p deep "deep.log") "deep")
        c (reap-ctx real root "lane-deep" [[(str (p ld "r.log")) (sha-of "r")]])
        r (verbs/reap c {:lane "lane-deep"})
        scan (fsp/scan-dir real (str ld))]
    (is (= [] (:debris r)))
    (is (true? (:store-suspect? r)))
    (is (seq (:errors scan)) "the directory past the depth cap is an error")
    (is (not-any? #(str/ends-with? % "deep.log") (:files scan)))
    (let [before (open-fds)
          _ (dotimes [_ 200] (fsp/scan-dir real (str ld)))
          after (open-fds)]
      (is (< (- after before) 10) (str "fds before " before ", after " after)))))

(deftest b6-1-the-scan-cap-counts-entries-that-cannot-be-read
  (let [[_ _ ld] (project "lane-cap")
        locked (p ld "locked")
        _ (dotimes [i 300] (touch! (p locked (str "f" i)) "x"))
        perms #(Files/setPosixFilePermissions locked (java.nio.file.attribute.PosixFilePermissions/fromString %))]
    (perms "r--------")
    (try
      (let [unreadable? (try (Files/readAttributes (p locked "f0") BasicFileAttributes ^"[Ljava.nio.file.LinkOption;" nofollow)
                             false
                             (catch java.nio.file.AccessDeniedException _ true))
            scan (if unreadable?
                   (scan-with (str ld) 100)
                   ;; this user reads the entries anyway (root): make them vanish through the seam
                   (call-with-attrs (fn [d sp] (when-not (str/starts-with? (str (.getFileName ^Path sp)) "f")
                                                 (real-attrs-of d sp)))
                                    #(scan-with (str ld) 100)))]
        (println "B6-1 cap: entries unreadable for this user?" unreadable?)
        (is (true? (:truncated? scan)))
        (is (<= (count (:errors scan)) 101) "the error list is bounded by the cap"))
      (finally (perms "rwx------")))))

(deftest rename-rule-a-recorded-file-missing-from-the-scan-blocks-debris
  (let [real (fsp/local-fs)
        [root _ ld] (project "lane-rn")
        recorded (str (p ld "sub" "a.log"))
        _ (touch! (p ld "sub.bak" "a.log") "a")
        c (reap-ctx real root "lane-rn" [[recorded (sha-of "a")]])
        r (verbs/reap c {:lane "lane-rn"})]
    (is (= [] (:debris r)))
    (is (= [(str (p ld "sub.bak" "a.log"))] (:unverified r)))
    (is (true? (:store-suspect? r)))
    (is (some #{:record-file-missing} (:suspect-why r)))
    (is (= 1 (count (:missing-records r))))))

(deftest n6-5-a-scan-that-throws-is-scan-failed-and-reap-says-so
  (let [real (fsp/local-fs)
        [root _ ld] (project "lane-sf")
        _ (touch! (p ld "a.log") "a")]
    (is (= {:status :scan-failed}
           (with-redefs-fn {#'fsp/scan* (fn [& _] (throw (java.io.IOException. "boom")))}
             #(fsp/scan-dir real (str ld)))))
    (doseq [st [:scan-failed :unsupported-fs]]
      (let [fs (reify fsp/IArtifactFs
                 (stat [_ path] (fsp/stat real path))
                 (hash-file [_ r path] (fsp/hash-file real r path))
                 (canonical [_ path] (fsp/canonical real path))
                 (find-project-root [_ d] (fsp/find-project-root real d))
                 (project-id [_ r] (fsp/project-id real r))
                 (scan-dir [_ _] {:status st}))
            c (assoc (reap-ctx real root "lane-sf" []) :fs fs)
            r (verbs/reap c {:lane "lane-sf"})]
        (is (= :report (:status r)) (str st))
        (is (= [] (:debris r)))
        (is (true? (:store-suspect? r)))
        (is (not (str/includes? (str (:note r)) "does not exist")))
        (is (str/includes? (str (:note r)) "scan failed"))))))

;; ---------------------------------------------------------------- B7-1: hard links whose other name is not in the walk

(defn- two-lanes
  "A project with lane hB holding recorded x.log and lane hA holding recorded
   a.log plus copy.log, a HARD link to hB/x.log. Answers [root hA hB ctx]."
  []
  (let [[root art ha] (project "hA")
        hb (p art "hB")
        x  (touch! (p hb "x.log") "x")
        _  (touch! (p ha "a.log") "a")
        _  (Files/createLink (p ha "copy.log") x)
        c  (reap-ctx (fsp/local-fs) root "hA" [[(str (p ha "a.log")) (sha-of "a")]])]
    (s/put-entry! (:store c) "hB" (str x) (sha-of "x"))
    [root ha hb c]))

(deftest b7-1-a-hard-link-to-a-recorded-file-of-another-lane-makes-the-lane-suspect
  (let [[_ ha _ c] (two-lanes)
        r (verbs/reap c {:lane "hA"})]
    (is (= [] (:debris r)) "the link is never debris")
    (is (true? (:store-suspect? r)))
    (is (some #{:hardlink-in-lane} (:suspect-why r)))
    (is (= [(str (p ha "copy.log"))] (:hardlinks r)))
    (is (= 1 (:hardlink-count r)))))

(deftest b7-1-a-hard-link-to-a-file-outside-the-artifacts-root-makes-the-lane-suspect
  (let [[root _ hd] (project "hD")
        secret (touch! (p root "SECRET.txt") "secret")
        _ (touch! (p hd "a.log") "a")
        _ (Files/createLink (p hd "k.log") secret)
        c (reap-ctx (fsp/local-fs) root "hD" [[(str (p hd "a.log")) (sha-of "a")]])
        r (verbs/reap c {:lane "hD"})]
    (is (= [] (:debris r)))
    (is (true? (:store-suspect? r)))
    (is (some #{:hardlink-in-lane} (:suspect-why r)))
    (is (= [(str (p hd "k.log"))] (:hardlinks r)))))

(deftest b7-1-register-refuses-a-hard-linked-file-and-reads-no-byte
  (let [[root ha _ c] (two-lanes)
        hd (p root ".hive" "artifacts" "hA")
        secret (touch! (p root "SECRET.txt") "secret")
        _ (Files/createLink (p hd "k.log") secret)
        digests (atom 0)
        real-digest @#'fsp/digest-channel]
    (with-redefs-fn {#'fsp/digest-channel (fn [& args] (swap! digests inc) (apply real-digest args))}
      (fn []
        (doseq [f [(p ha "copy.log") (p hd "k.log")]]
          (let [r (verbs/register c {:path (str f) :lane "hA" :kind "log"})]
            (is (= :refused (:status r)) (str f))
            (is (= :hardlinked (:why r)) (str f))
            (is (not (str/includes? (pr-str r) (sha-of "secret"))))
            (is (not (str/includes? (pr-str r) (sha-of "x"))))))
        (is (zero? @digests) "no byte of a hard-linked file was hashed")
        (is (= :registered (:status (verbs/register c {:path (str (touch! (p ha "fresh.log") "fresh")) :lane "hA" :kind "log"}))))
        (is (= 1 @digests) "the plain file is hashed: the spy sees reads")))))

(deftest b7-1-verify-reports-a-recorded-file-that-gained-a-name-and-hashes-nothing
  (let [[_ _ hb c] (two-lanes)
        r (verbs/verify c {:lane "hB"})
        row (first (:rows r))]
    (is (= :hardlinked (:status row)))
    (is (nil? (:actual row)))
    (is (= 1 (get-in r [:summary :hardlinked])))
    (is (= (str (p hb "x.log")) (:path row)))))

(deftest b7-1-a-hard-link-pair-inside-one-lane-is-an-alias-and-a-hard-link
  (let [[root _ ld] (project "hP")
        owned (touch! (p ld "x.log") "x")
        _ (Files/createLink (p ld "y.log") owned)
        c (reap-ctx (fsp/local-fs) root "hP" [[(str owned) (sha-of "x")]])
        r (verbs/reap c {:lane "hP"})]
    (is (= [] (:debris r)))
    (is (some #{:alias-in-lane} (:suspect-why r)))
    (is (some #{:hardlink-in-lane} (:suspect-why r)))
    (is (= 2 (:hardlink-count r)))))

(deftest b7-1-a-quiet-honest-lane-with-subdirectories-still-names-its-debris
  (let [[root _ ld] (project "hQ")
        _ (touch! (p ld "a.log") "a")
        _ (touch! (p ld "d1" "d2" "b.log") "b")
        _ (Files/createDirectories (p ld "d1" "d3" "d4") no-attrs)
        _ (touch! (p ld "junk.log") "junk")
        c (reap-ctx (fsp/local-fs) root "hQ" [[(str (p ld "a.log")) (sha-of "a")]
                                              [(str (p ld "d1" "d2" "b.log")) (sha-of "b")]])
        scan (fsp/scan-dir (fsp/local-fs) (str ld))
        r (verbs/reap c {:lane "hQ"})]
    (is (= [] (:hardlinks scan)) "a directory with subdirectories is not a hard link")
    (is (= [] (:aliases scan)))
    (is (= [(str (p ld "junk.log"))] (:debris r)))
    (is (false? (:store-suspect? r)))
    (is (= [] (:suspect-why r)))
    (is (= 0 (:hardlink-count r)))))

;; ---------------------------------------------------------------- round-7 nits

(deftest n7-2-a-trust-test-that-throws-an-error-is-no-trust-and-reap-answers
  (let [[root _ ld] (project "hT")
        _ (touch! (p ld "a.log") "a")
        _ (touch! (p ld "junk.log") "junk")
        c (assoc (reap-ctx (fsp/local-fs) root "hT" [[(str (p ld "a.log")) (sha-of "a")]])
                 :trusted-store? (fn [_] (throw (AssertionError. "boom"))))
        r (verbs/reap c {:lane "hT"})]
    (is (= :report (:status r)))
    (is (= [] (:debris r)))
    (is (some #{:store-not-trusted} (:suspect-why r)))))

(deftest n7-3-scan-errors-have-their-own-reason
  (let [[root _ ld] (project "hE")
        _ (touch! (p ld "a.log") "a")
        fs (reify fsp/IArtifactFs
             (stat [_ path] (fsp/stat (fsp/local-fs) path))
             (hash-file [_ r path] (fsp/hash-file (fsp/local-fs) r path))
             (canonical [_ path] (fsp/canonical (fsp/local-fs) path))
             (find-project-root [_ d] (fsp/find-project-root (fsp/local-fs) d))
             (project-id [_ r] (fsp/project-id (fsp/local-fs) r))
             (scan-dir [_ d] (update (fsp/scan-dir (fsp/local-fs) d) :errors conj (str d "/locked"))))
        c (assoc (reap-ctx (fsp/local-fs) root "hE" [[(str (p ld "a.log")) (sha-of "a")]]) :fs fs)
        r (verbs/reap c {:lane "hE"})]
    (is (some #{:scan-errors} (:suspect-why r)))
    (is (not-any? #{:unreadable-records} (:suspect-why r)) "no record is unreadable")
    (is (= [(str ld "/locked")] (:scan-errors r)))))

(deftest n7-4-and-n7-5-the-unverified-list-is-capped-and-a-missing-record-names-the-fix
  (let [[root _ ld] (project "hM")
        _ (dotimes [i (+ 5 core/max-reply-paths)] (touch! (p ld (str "u" i ".log")) "u"))
        c (reap-ctx (fsp/local-fs) root "hM" [[(str (p ld "gone.log")) (sha-of "g")]])
        r (verbs/reap c {:lane "hM"})]
    (is (= core/max-reply-paths (count (:unverified r))))
    (is (= (+ 5 core/max-reply-paths) (:unverified-count r)))
    (is (some #{:record-file-missing} (:suspect-why r)))
    (is (str/includes? (str (:fix r)) "restore the file"))
    (is (str/includes? (str (:fix r)) ":missing-records"))
    (doseq [w ["symbolic link" "alias" "more than one name" "cap" ":scan-errors" "missing" "store-read-bounded"]]
      (is (str/includes? (:note r) w) w))))

;; ---------------------------------------------------------------- round-8 nits

(deftest n8-4-a-trust-test-that-is-interrupted-restores-the-flag
  (let [[root _ ld] (project "hI")
        _ (touch! (p ld "a.log") "a")
        _ (touch! (p ld "junk.log") "junk")
        c (assoc (reap-ctx (fsp/local-fs) root "hI" [[(str (p ld "a.log")) (sha-of "a")]])
                 :trusted-store? (fn [_] (throw (InterruptedException.))))
        r (try (verbs/reap c {:lane "hI"})
               (finally (Thread/interrupted)))]
    (is (= :report (:status r)))
    (is (= [] (:debris r)) "an interrupt is no trust, so nothing is debris")
    (is (some #{:store-not-trusted} (:suspect-why r)))))

(deftest n8-4-a-trust-test-that-throws-a-virtual-machine-error-travels-on
  (let [[root _ ld] (project "hV")
        _ (touch! (p ld "a.log") "a")
        c (assoc (reap-ctx (fsp/local-fs) root "hV" [[(str (p ld "a.log")) (sha-of "a")]])
                 :trusted-store? (fn [_] (throw (OutOfMemoryError. "boom"))))]
    (is (thrown? OutOfMemoryError (verbs/reap c {:lane "hV"})))))

(deftest n8-5-a-hard-link-names-the-fix
  (let [[_ ha _ c] (two-lanes)
        r (verbs/reap c {:lane "hA"})]
    (is (some #{:hardlink-in-lane} (:suspect-why r)))
    (is (str/includes? (str (:fix r)) "plain copy"))
    (is (str/includes? (str (:fix r)) "cp -p"))
    (is (str/includes? (str (:fix r)) "remove the extra name"))
    (testing "a quiet lane carries no :fix"
      (let [[root _ ld] (project "hN")
            _ (touch! (p ld "a.log") "a")
            q (reap-ctx (fsp/local-fs) root "hN" [[(str (p ld "a.log")) (sha-of "a")]])]
        (is (nil? (:fix (verbs/reap q {:lane "hN"}))))))))

(deftest n8-6-every-list-of-a-huge-lane-is-capped-with-its-exact-count
  (let [[root _ ld] (project "hC")
        n (+ 3 core/max-reply-paths)
        _ (dotimes [i n] (touch! (p ld (format "u%03d.tmp" i)) "u"))
        _ (dotimes [i n] (Files/createSymbolicLink (p ld (format "l%03d" i)) ld no-attrs))
        c (reap-ctx (fsp/local-fs) root "hC" [[(str (p ld "gone.log")) (sha-of "g")]])
        r (verbs/reap c {:lane "hC"})]
    (doseq [[k ck] [[:debris :debris-count] [:unverified :unverified-count]
                    [:symlink-skipped :symlink-skipped-count]
                    [:missing-records :missing-records-count]]]
      (is (<= (count (get r k)) core/max-reply-paths) (name k))
      (is (number? (get r ck)) (name ck)))
    (is (= n (:symlink-skipped-count r)))
    (is (= 1 (:missing-records-count r)))
    (testing "a truncated lane with many recorded files caps :missing-records too"
      (let [[r2 _ l2] (project "hC2")
            nn (+ 3 core/max-reply-paths)
            recs (mapv (fn [i] [(str (p l2 (format "g%03d.log" i))) (sha-of "g")]) (range nn))
            c2 (reap-ctx (fsp/local-fs) r2 "hC2" recs)
            r2r (verbs/reap c2 {:lane "hC2"})]
        (is (= nn (:missing-records-count r2r)))
        (is (= core/max-reply-paths (count (:missing-records r2r))))))))

(deftest n8-6-a-truncated-lane-caps-and-counts-the-missing-records
  (let [[root _ ld] (project "hT2")
        _ (touch! (p ld "a.log") "a")
        n  (+ 3 core/max-reply-paths)
        c  (reap-ctx (fsp/local-fs) root "hT2"
                     (conj (mapv (fn [i] [(str (p ld (str "gone" i ".log"))) (sha-of "g")]) (range n))
                           [(str (p ld "a.log")) (sha-of "a")]))
        r  (verbs/reap c {:lane "hT2"})]
    (is (= n (:missing-records-count r)))
    (is (= core/max-reply-paths (count (:missing-records r))))))

(deftest n8-9-the-note-names-the-last-two-reasons
  (let [[root _ ld] (project "hU")
        _ (touch! (p ld "a.log") "a")
        c (reap-ctx (fsp/local-fs) root "hU" [[(str (p ld "a.log")) (sha-of "a")]])
        n (:note (verbs/reap c {:lane "hU"}))]
    (doseq [w [":unkeyable-file" ":no-record-inside-lane"]]
      (is (str/includes? n w) w))))

(deftest n7-1-a-direct-child-swapped-to-a-like-directory-during-the-walk-is-suspect
  (let [real (fsp/local-fs)
        [root _ ld] (project "hK")
        owned (str (p ld "sub" "owned.log"))
        _ (touch! (p ld "sub.real" "owned.log") "owned")
        _ (Files/createSymbolicLink (p ld "sub") (p ld "sub.real") no-attrs)
        parked (tmp)
        swap  (fn [lexical]
                (when (= lexical (str (p ld "sub.real")))
                  (Files/move (p ld "sub.real") (p parked "sub.real")
                              (make-array StandardCopyOption 0))
                  (Files/move (p ld "sub") (p ld "sub.bak") (make-array StandardCopyOption 0))
                  (Files/move (p parked "sub.real") (p ld "sub.real")
                              (make-array StandardCopyOption 0))))
        scan (scan-with (str ld) fsp/max-scan-entries {:before-open swap})
        c (assoc (reap-ctx real root "hK" [[owned (sha-of "owned")]])
                 :fs (seam-fs real {:before-open swap}))
        r (verbs/reap c {:lane "hK"})]
    (is (true? (:children-changed? scan)) "a direct child changed identity")
    (is (= [] (:debris r)))
    (is (true? (:store-suspect? r)))
    (is (some #{:lane-changed-during-scan} (:suspect-why r)))
    (testing "a quiet lane does not report it"
      (is (false? (:children-changed? (fsp/scan-dir real (str ld))))))))

(deftest n6-2-the-hash-budget-bounds-the-number-of-reads-of-one-call
  (let [[root _ ld] (project "hB")
        paths (mapv #(p ld (str "a" % ".log")) (range 3))
        _ (doseq [f paths] (touch! f "x"))
        files (mapv str paths)
        c (assoc (reap-ctx (fsp/local-fs) root "hB" (mapv (fn [f] [f (sha-of "x")]) files))
                 :hash-budget 1)
        r (verbs/reap c {:lane "hB"})]
    (is (= 1 (:keep r)) "only the first file could be hash-checked")
    (is (= 2 (:drifted-count r)))
    (is (= 2 (count (filter #(nil? (:actual %)) (:drifted r))))
        "the files past the budget answer a nil :actual: drifted, kept, never debris")
    (is (= [] (:debris r)))
    (testing "the budget is per call, not global: the next call reads again"
      (let [c2 (assoc c :hash-budget 3)]
        (is (= 3 (:keep (verbs/reap c2 {:lane "hB"}))))))))

(deftest n8-8-a-file-system-without-the-unix-view-answers-unsupported-fs
  (let [[_ _ ld] (project "hX")
        _ (touch! (p ld "a.log") "a")
        off  #(with-redefs-fn {#'fsp/unix-view? (constantly false)} %)
        scan (off #(fsp/scan-dir (fsp/local-fs) (str ld)))
        h    (off #(hash! (fsp/local-fs) (str (.getParent ld)) (p ld "a.log")))]
    (is (= :unsupported-fs (:status scan)) "the walk needs a link count")
    (is (= :unsupported-fs (:status h)) "so does the hash, before any byte")))

(deftest n8-8-the-note-says-nlink-on-cifs-and-fuse-may-not-be-meaningful
  (let [[root _ ld] (project "hF")
        _ (touch! (p ld "a.log") "a")
        c (reap-ctx (fsp/local-fs) root "hF" [[(str (p ld "a.log")) (sha-of "a")]])
        n (:note (verbs/reap c {:lane "hF"}))]
    (doseq [w ["nlink" "CIFS" "FUSE" "may not be meaningful" ":hardlink-in-lane"]]
      (is (str/includes? n w) w))))
