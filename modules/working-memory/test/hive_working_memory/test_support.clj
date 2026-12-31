(ns hive-working-memory.test-support
  "Temp directories for store tests: each store a test opens lives in its own
   directory under one per-test root, and the fixture closes every store and
   deletes the root afterwards."
  (:require [hive-working-memory.config :as config])
  (:import (java.io File)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:dynamic *root*
  "The temp root of the running test, bound by `with-temp-root`."
  nil)

(def ^:dynamic *opened*
  "An atom of the stores the running test opened."
  nil)

(defn delete-tree!
  "Delete FILE and everything under it. Answers nil."
  [^File file]
  (when (.isDirectory file)
    (doseq [^File f (.listFiles file)] (delete-tree! f)))
  (.delete file)
  nil)

(defn temp-dir!
  "A fresh directory under *root*."
  ^String []
  (let [d (File. ^File *root* (str (random-uuid)))]
    (.mkdirs d)
    (.getAbsolutePath d)))

(defn open-at!
  "Open a datalevin store at PATH and track it for closing."
  [path]
  (let [s (config/open-store {:backend :datalevin :path path})]
    (swap! *opened* conj s)
    s))

(defn make-store
  "A zero-arg factory for the conformance suite: a fresh, empty store in its
   own temp directory per call."
  []
  (open-at! (temp-dir!)))

(defn with-temp-root
  "clojure.test :each fixture: bind a temp root, run, close every store the
   test opened and delete the root."
  [f]
  (let [root (.toFile (Files/createTempDirectory "hive-wm-test" (make-array FileAttribute 0)))
        opened (atom [])]
    (try
      (binding [*root* root *opened* opened]
        (f))
      (finally
        (doseq [s @opened] (config/close-store! s))
        (delete-tree! root)))))
