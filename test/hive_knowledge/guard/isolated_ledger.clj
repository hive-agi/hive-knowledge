(ns hive-knowledge.guard.isolated-ledger
  "Test support: keep the guard's durable ledger out of the user's real file.

   `hive-knowledge.guard.addon/*default-ledger-path*` is where an addon booted
   without `:ledger-path` appends refusals, and by default that is the live
   ~/.config/hive-mcp/guard-ledger.ednl that production mode decisions count.
   A test that forgets to opt out puts its rule ids into that count
   (GUARD-TEST-REAL-LEDGER). `isolated-ledger` is the one fixture every
   namespace that boots the addon installs, so a forgotten opt-out lands in a
   temp file instead.

   The fixture also checks the real file after each test. It cannot compare
   hashes: a live hive-mcp appends to the same file while tests run. It reads
   only what was appended during the test and refuses any line naming a test
   rule, which the live server never writes."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [is]]
            [hive-knowledge.guard.addon :as ga])
  (:import [java.io RandomAccessFile]))

(def real-ledger-path
  "The production default, captured before any fixture rebinds it."
  ga/*default-ledger-path*)

(defn test-rule-id?
  "Is `rule-id` one only a test defines? Test rules live under `:t/` or carry
   a `test-` name; production rules do neither."
  [rule-id]
  (boolean
   (and (keyword? rule-id)
        (or (= "t" (namespace rule-id))
            (str/starts-with? (name rule-id) "test-")))))

(defn- file-length [path]
  (let [f (io/file path)] (if (.exists f) (.length f) 0)))

(defn- appended-since
  "The text appended to `path` after byte `offset`; empty when nothing was."
  [path offset]
  (let [len (file-length path)]
    (if (<= len offset)
      ""
      (with-open [raf (RandomAccessFile. (io/file path) "r")]
        (let [buf (byte-array (- len offset))]
          (.seek raf offset)
          (.readFully raf buf)
          (String. buf "UTF-8"))))))

(defn- rule-id-of
  "The :rule-id of a ledger line, or nil. A line truncated by a kill during an
   append is not a test rule, so an unreadable line answers nil."
  [line]
  (try (:rule-id (edn/read-string line))
       (catch Exception _unreadable-line nil)))

(defn test-lines-appended
  "Lines appended to the ledger at `path` after byte `offset` whose rule id is
   a test rule. Pure over the file: no binding, no addon state."
  [path offset]
  (->> (str/split-lines (appended-since path offset))
       (filter #(test-rule-id? (rule-id-of %)))
       vec))

(defn isolated-ledger*
  "The fixture, guarding the ledger at `real-path`: bind the default ledger to
   a temp file for the test, delete it afterwards, and assert `real-path`
   gained no test rule meanwhile."
  [real-path]
  (fn [f]
    (let [tmp    (str (System/getProperty "java.io.tmpdir")
                      "/guard-ledger-test-" (System/nanoTime) ".ednl")
          offset (file-length real-path)]
      (binding [ga/*default-ledger-path* tmp]
        (try
          (f)
          (finally
            (io/delete-file (io/file tmp) true)
            (is (= [] (test-lines-appended real-path offset))
                (str "a test wrote to the real guard ledger " real-path))))))))

(def isolated-ledger
  "The fixture over the real ledger. `(use-fixtures :each isolated-ledger)` in
   every namespace that boots the guard addon."
  (isolated-ledger* real-ledger-path))
