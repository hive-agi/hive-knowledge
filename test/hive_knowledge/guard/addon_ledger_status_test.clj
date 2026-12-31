(ns hive-knowledge.guard.addon-ledger-status-test
  "The addon's status surfaces the ledger it appends to and the unjudged
   lines other writers appended. Kept from hive-knowledge.guard.ledger-test
   (staging 2b651a7/03ce092) when the ledger itself moved to
   hive-guard.core.ledger; the pure ledger cases live in
   hive-guard.core.ledger-external-test."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is use-fixtures]]
            [hive-addon.protocol :as proto]
            [hive-knowledge.guard.addon :as ga]
            [hive-knowledge.guard.isolated-ledger :as il]))

(use-fixtures :each il/isolated-ledger)

(defn- tmp-path []
  (str (System/getProperty "java.io.tmpdir")
       "/hk-guard-addon-ledger-status-" (System/nanoTime) ".ednl"))

(deftest guard-status-exposes-append-path-and-external-count
  (let [p (tmp-path)
        a (ga/make-addon)]
    (try
      (proto/initialize! a {:sources [] :ledger-path p})
      (is (= p (:ledger-path (ga/status))))
      (proto/shutdown! a)
      (is (nil? (:ledger-path (ga/status)))
          "shutdown must not advertise a closed sink")
      (spit p (str (pr-str {:rule-id :guard/unjudged :reason "transport failed"
                            :tool "Bash" :at 123}) "\n") :append true)
      (proto/initialize! a {:sources [] :ledger-path p})
      (is (= 1 (get-in (ga/status) [:ledger :unjudged])))
      (is (= 0 (get-in (ga/status) [:ledger :denied])))
      (finally (proto/shutdown! a)
               (io/delete-file (io/file p) true)))))
