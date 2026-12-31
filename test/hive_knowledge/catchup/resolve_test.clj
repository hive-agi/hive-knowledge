(ns hive-knowledge.catchup.resolve-test
  "Facets for the requiring-resolve helpers, driven by their `m/=>` contracts."
  (:require [clojure.test :refer [deftest is]]
            [hive-knowledge.catchup.resolve :as resolve]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(hst/deftrifecta-from-schema resolve!-law
  hive-knowledge.catchup.resolve/resolve!
  {:in          [:cat [:enum 'clojure.core/inc 'clojure.core/str 'clojure.string/join]]
   :out         [:fn #(instance? clojure.lang.Var %)]
   :rel         (fn [[sym] out] (= sym (symbol out)))
   ;; the output schema is a bare predicate, so malli derives no mutants of it
   :mutation    false
   :num-tests   30})

(deftest-golden resolve-outcomes-golden
  "test/golden/catchup/resolve-outcomes.edn"
  {:present (str (symbol (resolve/try-resolve-sym 'clojure.core/inc)))
   :missing (resolve/try-resolve-sym 'no.such.ns/missing)
   :throws  (try (resolve/resolve! 'no.such.ns/missing) :no-throw
                 (catch clojure.lang.ExceptionInfo e (ex-data e)))})

(deftest get-memory-entry-never-throws
  (is (contains? #{nil true} (some-> (resolve/get-memory-entry "no-such-id-zzz") map?))))
