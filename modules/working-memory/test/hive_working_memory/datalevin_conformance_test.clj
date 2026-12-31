(ns hive-working-memory.datalevin-conformance-test
  "The hive-spi working-memory conformance suite (every case, none skipped)
   against the datalevin store, one temp directory per store."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [hive-spi.working-memory.conformance :as conf]
            [hive-working-memory.test-support :as ts]))

(use-fixtures :each ts/with-temp-root)

(conf/defconformance datalevin ts/make-store {})

(deftest suite-is-the-full-shipped-suite
  ;; A guard against silently running a shorter suite. The hive-spi 1.4.21 jar
  ;; ships 34 cases (planning notes counted 33; the jar is the authority) and
  ;; this namespace skips none: defconformance above emits one deftest each.
  (is (= 34 (count conf/case-ids)))
  (is (= (count conf/case-ids) (count (distinct conf/case-ids)))))
