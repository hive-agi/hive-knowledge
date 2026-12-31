;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.artifacts.fs-port-test
  "The real LocalFs, in temp directories only: symbolic links are skipped and
   reported, never traversed, and no verb of the lane removes a file."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-knowledge.artifacts.fs-port :as fsp]
            [hive-knowledge.artifacts.stubs :as s]
            [hive-knowledge.artifacts.verbs :as verbs])
  (:import (java.nio.file Files Path)
           (java.nio.file.attribute FileAttribute)))

(def ^:private no-attrs (make-array FileAttribute 0))

(def ^:private made-dirs (atom []))

(defn- tmp ^Path []
  (let [d (.toRealPath (Files/createTempDirectory "artifacts-test" no-attrs) (make-array java.nio.file.LinkOption 0))]
    (swap! made-dirs conj d)
    d))

(defn- rm-tree!
  "Remove a temp tree this test made. Links are removed, never followed."
  [^Path d]
  (when (Files/exists d (into-array java.nio.file.LinkOption [java.nio.file.LinkOption/NOFOLLOW_LINKS]))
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

(defn- link! [^Path from ^Path to] (Files/createSymbolicLink from to no-attrs))

(defn- project
  "A temp project (a .git dir) with lane directory; returns [root lane-dir]."
  [lane]
  (let [root (tmp)]
    (Files/createDirectories (p root ".git") no-attrs)
    (Files/createDirectories (p root ".hive" "artifacts" lane) no-attrs)
    [root (p root ".hive" "artifacts" lane)]))

(deftest scan-dir-skips-symlinks-and-never-traverses-them
  (let [fs (fsp/local-fs)
        [root ld] (project "lane-x")
        outside (tmp)
        _ (touch! (p outside "secret.txt") "outside")
        _ (touch! (p ld "real.log") "real")
        _ (touch! (p ld "sub" "deep.log") "deep")
        _ (link! (p ld "repo") outside)
        _ (link! (p ld "file-link") (p outside "secret.txt"))
        r (fsp/scan-dir fs (str ld))]
    (is (= :ok (:status r)))
    (is (= [(str (p ld "real.log")) (str (p ld "sub" "deep.log"))] (:files r)))
    (is (= #{(str (p ld "repo")) (str (p ld "file-link"))} (set (:symlinks r))))
    (is (not-any? #(str/includes? % "secret.txt") (:files r)) "nothing behind a link is listed")
    (testing "the verbs report :symlink-skipped and leave every file in place"
      (let [c {:store (s/store) :fs fs :project-root (str root)
               :now-iso (constantly "2026-11-30T14:00:00Z") :schema (s/schema-port)}
            rep (verbs/reap c {:lane "lane-x"})]
        (is (= :report (:status rep)))
        (is (= 2 (count (:symlink-skipped rep))))
        (is (true? (:store-suspect? rep)))
        (is (= [] (:debris rep)))
        (is (.exists (.toFile (p outside "secret.txt"))))
        (is (.exists (.toFile (p ld "real.log"))))))))

(deftest a-symlinked-lane-directory-is-refused
  (let [fs (fsp/local-fs)
        root (tmp)
        real (tmp)
        _ (Files/createDirectories (p root ".git") no-attrs)
        _ (Files/createDirectories (p root ".hive" "artifacts") no-attrs)
        _ (touch! (p real "a.log") "a")
        _ (link! (p root ".hive" "artifacts" "lane-l") real)]
    (is (= :symlink-root (:status (fsp/scan-dir fs (str (p root ".hive" "artifacts" "lane-l"))))))
    (let [c {:store (s/store) :fs fs :project-root (str root)
             :now-iso (constantly "x") :schema (s/schema-port)}
          r (verbs/reap c {:lane "lane-l"})]
      (is (= :refused (:status r)))
      (is (= :symlink-root (:why r))))))

(deftest a-symlinked-artifacts-parent-is-refused
  (let [fs (fsp/local-fs)
        root (tmp)
        real (tmp)
        _ (Files/createDirectories (p root ".git") no-attrs)
        _ (Files/createDirectories (p root ".hive") no-attrs)
        _ (touch! (p real "lane-p" "a.log") "a")
        _ (link! (p root ".hive" "artifacts") real)
        c {:store (s/store) :fs fs :project-root (str root)
           :now-iso (constantly "x") :schema (s/schema-port)}
        r (verbs/reap c {:lane "lane-p"})]
    (is (= :refused (:status r)))
    (is (= :root-symlinked (:why r)))
    (is (.exists (.toFile (p real "lane-p" "a.log"))))))

(deftest register-refuses-a-file-behind-a-symlinked-parent-and-a-symlinked-file
  (let [fs (fsp/local-fs)
        [root ld] (project "lane-r")
        outside (tmp)
        _ (touch! (p outside "o.log") "o")
        _ (link! (p ld "dir") outside)
        _ (link! (p ld "f.log") (p outside "o.log"))
        c {:store (s/store) :fs fs :project-root (str root)
           :now-iso (constantly "2026-11-30T14:00:00Z") :schema (s/schema-port)}]
    (doseq [f [(p ld "dir" "o.log") (p ld "f.log")]]
      (let [r (verbs/register c {:path (str f) :lane "lane-r" :kind "log"})]
        (is (= :refused (:status r)) (str f))
        (is (= :symlink (:why r)))))))

(deftest canonical-uses-the-real-parent-and-the-leaf-as-is
  (let [fs (fsp/local-fs)
        [_ ld] (project "lane-c")
        _ (touch! (p ld "a.log") "a")]
    (is (= (str (p ld "a.log")) (fsp/canonical fs (str ld "/./sub/../a.log")) ) "dot segments normalise")
    (is (= (str (p ld "a.log")) (fsp/canonical fs (str ld "//a.log"))))
    (is (nil? (fsp/canonical fs "/nonexistent-dir-xyz/a.log")))))

(deftest find-project-root-walks-up-and-refuses-when-there-is-none
  (let [fs (fsp/local-fs)
        [root ld] (project "lane-f")
        deep (p ld "x" "y")]
    (Files/createDirectories deep no-attrs)
    (is (= (str root) (fsp/find-project-root fs (str deep))))
    (is (= (str root) (fsp/find-project-root fs (str root))))
    (is (nil? (fsp/find-project-root fs "/nonexistent-dir-xyz")))))

(deftest sha256-streams-large-files
  (let [fs (fsp/local-fs)
        [_ ld] (project "lane-s")
        f (p ld "big.bin")]
    (with-open [o (io/output-stream (.toFile f))]
      (dotimes [_ 40] (.write o (byte-array 65536 (byte 7)))))
    (is (= 64 (count (:sha (fsp/hash-file fs (str (.getParent ld)) (str f))))))
    (is (= :missing (:status (fsp/hash-file fs (str (.getParent ld)) (str (p ld "nope"))))))))

(deftest end-to-end-register-list-verify-reap-on-the-real-fs
  (let [fs (fsp/local-fs)
        [root ld] (project "lane-e")
        _ (touch! (p ld "a.log") "alpha")
        _ (touch! (p ld "junk.tmp") "junk")
        st (s/store)
        c {:store st :fs fs :project-root (str root)
           :now-iso (constantly "2026-11-30T14:00:00Z") :schema (s/schema-port)
           :trusted-store? s/trusted-record-store?}
        r (verbs/register c {:path (str (p ld "a.log")) :lane "lane-e" :kind "log"})]
    (is (= :registered (:status r)))
    (is (= :ok (:status (verbs/list-lane c {:lane "lane-e"}))))
    (is (= 1 (get-in (verbs/verify c {:lane "lane-e"}) [:summary :ok])))
    (let [rep (verbs/reap c {:lane "lane-e"})]
      (is (= [(str (p ld "junk.tmp"))] (:debris rep)))
      (is (.exists (.toFile (p ld "junk.tmp"))) "report only"))
    (spit (.toFile (p ld "a.log")) "changed")
    (is (= 1 (get-in (verbs/verify c {:lane "lane-e"}) [:summary :drifted])))))

(defn- mkfifo! [^Path f]
  (let [pr (.start (ProcessBuilder. ^java.util.List ["mkfifo" (str f)]))]
    (is (zero? (.waitFor pr)) "mkfifo")))

(deftest v1-real-fs-sha256-never-opens-a-device-a-fifo-or-a-link
  (let [fs (fsp/local-fs)
        [_ ld] (project "lane-h")
        outside (tmp)
        _ (touch! (p outside "o.txt") "outside")
        _ (link! (p ld "lnk") (p outside "o.txt"))
        _ (mkfifo! (p ld "fifo"))
        _ (Files/createDirectories (p ld "adir") no-attrs)]
    (doseq [[path why] [["/dev/zero" :outside-root] [(str (p ld "fifo")) :not-regular-file]
                        [(str (p ld "adir")) :not-regular-file] [(str (p ld "lnk")) :symlink]]]
      (let [r (fsp/hash-file fs (str (.getParent ld)) path)]
        (is (= why (:status r)) (str "no hash, no hang: " path))
        (is (nil? (:sha r)))))))

(deftest v1-real-fs-verify-and-list-report-every-hostile-record-and-hash-nothing-else
  (let [fs (fsp/local-fs)
        [root ld] (project "lane-v")
        outside (tmp)
        _ (touch! (p outside "o.txt") "outside")
        _ (touch! (p ld "good.log") "good")
        _ (link! (p ld "lnk") (p outside "o.txt"))
        _ (mkfifo! (p ld "fifo"))
        _ (Files/createDirectories (p ld "adir") no-attrs)
        st (s/store)
        c {:store st :fs fs :project-root (str root)
           :now-iso (constantly "2026-11-30T14:00:00Z") :schema (s/schema-port)}
        sha (apply str (repeat 64 "a"))
        by-path (fn [rows] (into {} (map (juxt :path identity)) rows))
        paths {"/dev/zero" :outside-root
               (str (p outside "o.txt")) :outside-root
               (str ld "/../../../../etc/passwd") :outside-root
               (str (p ld "lnk")) :outside-root
               (str (p ld "fifo")) :not-regular-file
               (str (p ld "adir")) :not-regular-file
               "relative/x" :unparsed}]
    (s/put-entry! st "lane-v" (str (p ld "good.log")) (-> (verbs/register c {:path (str (p ld "good.log")) :lane "lane-v" :kind "log"}) :record :artifact/sha256))
    (doseq [[path _] paths] (s/put-entry! st "lane-v" path sha))
    (let [v (by-path (:rows (verbs/verify c {:lane "lane-v"})))
          l (by-path (:rows (verbs/list-lane c {:lane "lane-v"})))]
      (doseq [[path why] paths]
        (is (= why (:status (v path))) (str "verify " path))
        (is (= why (:path-status (l path))) (str "list " path))
        (is (nil? (:present? (l path)))))
      (is (= :ok (:status (v (str (p ld "good.log")))))))))
