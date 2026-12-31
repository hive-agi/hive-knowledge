(ns hive-knowledge.basic-tools.tools-test
  "Golden over the code supertool's dispatch: help, unknown command, and the
   missing-param guards (none of which reach a backend)."
  (:require [hive-knowledge.basic-tools.tools :as tools]
            [hive-test.golden :refer [deftest-golden]]))

(deftest-golden dispatch-guards
  "test/golden/basic_tools/tools/dispatch.edn"
  {:unknown   (tools/handle-code {"command" "nope"})
   :search    (tools/handle-code {"command" "search"})
   :sem-glob  (tools/handle-code {:command "semantic-glob"})
   :read      (tools/handle-code {"command" "smart-read"})
   :help-keys (-> (tools/handle-code {"command" "help"}) :content count)})
