(ns hive-knowledge.done-archive.conn-test
  "ensure-conn! against its Conn contract, and the shared range of the
   connection fns.

   The real store path is never opened: HIVE_DONE_ARCHIVE_PATH cannot be set
   from a running JVM, so the fixture parks an in-memory connection in
   conn-atom and ensure-conn! answers it as-is. reset-conn! and
   reset-schema-state! are NOT called: both release and reopen at db-path,
   the live store. Only their contract's range is checked here.
   Golden: facts about the connection, never the connection itself."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [hive-knowledge.done-archive :as da]
            [hive-knowledge.done-archive-test :as dat]
            [hive-knowledge.test-support.mem-store :as ms]
            [hive-test.golden :as golden]
            [malli.core :as m]))

(use-fixtures :each dat/done-archive-fixture)

(defn- range-of [s]
  (-> (get-in (m/function-schemas) ['hive-knowledge.done-archive s :schema]) m/form last))

(deftest ensure-conn-answers-the-parked-connection
  (let [parked @@#'da/conn-atom
        c (da/ensure-conn!)]
    (is (identical? parked c))
    (is (m/validate (range-of 'ensure-conn!) c))))

(deftest ensure-conn-is-idempotent
  (is (identical? (da/ensure-conn!) (da/ensure-conn!))))

(golden/deftest-golden conn-facts-golden
  "test/golden/done_archive/conn-facts.edn"
  (let [c (da/ensure-conn!)]
    (da/archive-done-task! {:id "conn-1" :title "T" :scope "hive"} {:dual-write? false})
    {:connection?     (ms/connection? c)
     :contract-holds? (m/validate (range-of 'ensure-conn!) c)
     :rejects-nil?    (not (m/validate (range-of 'ensure-conn!) nil))
     :rejects-a-map?  (not (m/validate (range-of 'reset-conn!) {:store {}}))
     :same-range?     (= (m/form (range-of 'ensure-conn!))
                         (m/form (range-of 'reset-conn!))
                         (m/form (range-of 'reset-schema-state!)))
     :rows-visible    (count (ms/q '[:find ?e :where [?e :done-task/id "conn-1"]] c))}))
