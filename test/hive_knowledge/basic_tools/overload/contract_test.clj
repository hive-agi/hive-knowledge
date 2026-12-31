(ns hive-knowledge.basic-tools.overload.contract-test
  "Golden over the overshadow handlers' fallback paths: with no carto event
   handler and no basic-tools-mcp on the test classpath, every handler answers
   its error content rather than throwing."
  (:require [hive-knowledge.basic-tools.overload :as overload]
            [hive-test.golden :refer [deftest-golden]]))

(deftest-golden fallback-responses
  "test/golden/basic_tools/overload/fallbacks.edn"
  {:glob  (overload/handle-glob-files {"pattern" "zzz-covf-*.qq" "path" "/nonexistent-covf"})
   :grep  (overload/handle-grep {"pattern" "zzqq" "path" "/nonexistent-covf"})
   :edit  (overload/handle-edit {"file_path" "/nonexistent-covf/x" "old_string" "a" "new_string" "b"})
   :read  (overload/handle-read-file {"path" "/nonexistent-covf/x"})})
