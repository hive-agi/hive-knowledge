(ns hive-knowledge.done-archive-addon-test
  "Golden over the hive.done-archive IAddon surface that needs no store:
   identity, capabilities, empty tools/hooks/schema, and the :down health of
   an uninitialized addon.

   initialize! and init-done-archive-addon! are NOT called: both open the
   done-archive Datahike store at its configured (production) path, and the
   addon has no seam to inject a store. Recorded in the batch report."
  (:require [clojure.test :refer [deftest is]]
            [hive-addon.protocol :as ap]
            [hive-addon.schema :as asch]
            [hive-dsl.result :as r]
            [hive-knowledge.done-archive-addon :as daa]
            [hive-test.golden :as golden]))

(golden/deftest-golden done-archive-addon-surface-golden
  "test/golden/done_archive_addon/surface.edn"
  (let [a (daa/make-addon)]
    {:addon-id       (ap/addon-id a)
     :addon-type     (ap/addon-type a)
     :capabilities   (vec (sort (ap/capabilities a)))
     :tools          (ap/tools a)
     :hooks          (ap/hooks a)
     :excluded-tools (vec (ap/excluded-tools a))
     :schema-ext     (ap/schema-extensions a)
     :health         (ap/health a)
     :shutdown       (ap/shutdown! a)}))

(deftest uninitialized-addon-conforms-to-leaf-schema
  (is (r/ok? (asch/validate-addon (daa/make-addon)))))
