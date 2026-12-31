(ns hive-knowledge.crystal.util-test
  "Trifecta for the crystal.util facade: try-resolve-sym is an alias of
   hive-addon.host/resolve-var — the law is resolution, not a wrapper."
  (:require [clojure.test :refer [deftest is]]
            [hive-schemas.test :as hst]
            [hive-knowledge.crystal.util :as util]))

;; The domain is any value; the range is a resolved Var or nil.
;; A golden must hold at least two different outputs, and the oracle is the
;; contract the alias promises: a resolvable fq-symbol -> the Var, anything else -> nil.
(hst/deftrifecta-from-schema try-resolve-sym-law
  hive-knowledge.crystal.util/try-resolve-sym
  {:in          [:cat [:or :symbol :string :nil :int]]
   :out         [:maybe [:fn var?]]
   :rel         (fn [[in] out]
                  (let [resolvable? (and (symbol? in)
                                         (namespace in)
                                         (try (do (requiring-resolve in) true)
                                              (catch Throwable _ false)))]
                    (if resolvable?
                      (var? out)
                      (nil? out))))
   :golden-path "test/golden/crystal/try-resolve-sym.edn"
   :num-tests   100})

(deftest try-resolve-sym-known-cases-test
  (is (var? (util/try-resolve-sym 'clojure.core/map)))
  (is (nil? (util/try-resolve-sym 'no.such.ns/fn)))
  (is (nil? (util/try-resolve-sym "clojure.core/map")) "strings are not resolved")
  (is (nil? (util/try-resolve-sym nil))))
