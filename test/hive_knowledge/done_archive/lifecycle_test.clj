(ns hive-knowledge.done-archive.lifecycle-test
  "Lifecycle attrs, timestamp coercion, absolute store path, file-store reopen."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.java.io :as io]
            [hive-knowledge.done-archive :as da]
            [hive-knowledge.done-archive-test :as dat]
            [hive-knowledge.test-support.mem-store :as ms])
  (:import [java.io File]
           [java.util Date UUID]))

(use-fixtures :each dat/done-archive-fixture)

(defn- row [id]
  (first (filter #(= id (:done-task/id %)) (da/query-done-tasks {:limit 100}))))

;; ---------------------------------------------------------------------------
;; UNIT
;; ---------------------------------------------------------------------------

(deftest lifecycle-fields-persist
  (let [done (Date. 1789000000000)]
    (is (:archived (da/archive-done-task!
                    {:id "lc-1" :title "T" :scope "hive"
                     :description "what was done"
                     :priority "high"
                     :created-at "2026-09-19T13:42:09-0300"
                     :started-at "2026-09-19T14:00:00.123-03:00[America/Fortaleza]"
                     :completed-at done}
                    {:dual-write? false})))
    (let [r (row "lc-1")]
      (is (= "what was done" (:done-task/description r)))
      (is (= "high" (:done-task/priority r)))
      (is (= (Date/from (java.time.Instant/parse "2026-09-19T16:42:09Z"))
             (:done-task/created-at r)))
      (is (= (Date/from (java.time.Instant/parse "2026-09-19T17:00:00.123Z"))
             (:done-task/started-at r)))
      (testing "completed-at is the transition time, archived-at the archive time"
        (is (= done (:done-task/completed-at r)))
        (is (.after ^Date (:done-task/archived-at r) done))))))

(deftest absent-lifecycle-fields-are-omitted
  (is (:archived (da/archive-done-task!
                  {:id "lc-2" :title "T" :scope "hive"
                   :started-at nil :created-at "not a date" :description "" :priority nil}
                  {:dual-write? false})))
  (let [r (row "lc-2")]
    (is (not-any? #(contains? r %)
                  [:done-task/created-at :done-task/started-at
                   :done-task/description :done-task/priority]))
    (is (= (:done-task/completed-at r) (:done-task/archived-at r)))))

(deftest keyword-priority-is-stored-as-name
  (da/archive-done-task! {:id "lc-3" :scope "hive" :priority :low} {:dual-write? false})
  (is (= "low" (:done-task/priority (row "lc-3")))))

(deftest ->inst-edge-cases
  (is (nil? (da/->inst nil)))
  (is (nil? (da/->inst "")))
  (is (nil? (da/->inst "   ")))
  (is (nil? (da/->inst 42)))
  (is (= (Date. 0) (da/->inst "1970-01-01T00:00:00Z")))
  (is (= (Date. 0) (da/->inst (java.time.Instant/ofEpochMilli 0)))))

(deftest db-path-is-absolute-and-cwd-independent
  (let [p (da/db-path)]
    (is (.isAbsolute (io/file p)))
    (is (= p (.getAbsolutePath (io/file p))))))

;; ---------------------------------------------------------------------------
;; PROPERTY
;; ---------------------------------------------------------------------------

(defspec ->inst-never-throws 100
  (prop/for-all [x gen/any-printable]
    (let [r (da/->inst x)] (or (nil? r) (instance? Date r)))))

(defspec ->inst-roundtrips-kanban-created-format 100
  (prop/for-all [secs (gen/choose 0 4102444800)]
    (let [inst (java.time.Instant/ofEpochSecond secs)
          s (.format (java.time.format.DateTimeFormatter/ofPattern "yyyy-MM-dd'T'HH:mm:ssZ")
                     (.atZone inst (java.time.ZoneId/of "America/Fortaleza")))]
      (= (Date/from inst) (da/->inst s)))))

;; ---------------------------------------------------------------------------
;; INTEGRATION: temp file store, norm 004 applies, rows survive a reopen
;; ---------------------------------------------------------------------------

(defn- delete-tree! [^File f]
  (when (.isDirectory f) (run! delete-tree! (.listFiles f)))
  (.delete f))

(deftest ^:integration file-store-reopen-keeps-lifecycle-attrs
  (let [root (io/file (System/getProperty "java.io.tmpdir") (str "da-lifecycle-" (UUID/randomUUID)))
        cfg (#'da/make-config {:db-path (.getPath (io/file root "datahike"))})
        conn-atom @#'da/conn-atom
        in-mem @conn-atom]
    (try
      (is (.isAbsolute (io/file (get-in cfg [:store :path]))))
      (.mkdirs root)
      (let [conn (ms/open! cfg)]
        (ms/ensure-norms! conn "hive_knowledge/norms/done-archive")
        (reset! conn-atom conn)
        (da/archive-done-task! {:id "fs-1" :scope "hive" :description "d" :priority "medium"
                                :created-at "2026-04-01T10:00:00-0300"}
                               {:dual-write? false})
        (reset! conn-atom in-mem)
        (ms/release! conn))
      (let [conn (ms/connect cfg)]
        (try
          (ms/ensure-norms! conn "hive_knowledge/norms/done-archive")
          (let [r (ms/pull conn '[*] [:done-task/id "fs-1"])]
            (is (= "d" (:done-task/description r)))
            (is (= "medium" (:done-task/priority r)))
            (is (inst? (:done-task/created-at r))))
          (is (= :db.type/instant
                 (:db/valueType ((ms/schema conn) :done-task/started-at))))
          (finally (ms/release! conn))))
      (finally
        (reset! conn-atom in-mem)
        (delete-tree! root)))))
