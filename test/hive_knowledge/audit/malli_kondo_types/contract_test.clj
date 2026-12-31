(ns hive-knowledge.audit.malli-kondo-types.contract-test
  "Facets for malli-kondo-types: the pure path law and a golden over an emit to
   a throwaway project root."
  (:require [clojure.string :as str]
            [hive-knowledge.audit.malli-kondo-types :as mkt]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(hst/deftrifecta-from-schema imports-config-path-law
  hive-knowledge.audit.malli-kondo-types/imports-config-path
  {:in          [:cat [:enum "/p" "/home/x/proj" "rel"]]
   :out         :string
   :rel         (fn [[root] out]
                  (and (str/starts-with? out root)
                       (str/ends-with? out "/.clj-kondo/imports/metosin/malli-types-clj/config.edn")))
   :golden-path "test/golden/audit/malli_kondo_types/imports-config-path.edn"})

(deftest-golden emit-to-temp-root
  "test/golden/audit/malli_kondo_types/emit.edn"
  (let [root (str (System/getProperty "java.io.tmpdir") "/covf-mkt-" (System/nanoTime))
        nses ['hive-knowledge.basic-tools.compression]
        a    (mkt/emit-types! root :nses nses)
        b    (mkt/emit-types! root :nses nses)
        none (mkt/emit-types! root :nses ['clojure.string])]
    {:first  (:status a)
     :second (:status b)
     :empty  (dissoc none :path)
     :fns    (:fn-count a)}))
