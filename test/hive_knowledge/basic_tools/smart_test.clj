(ns hive-knowledge.basic-tools.smart-test
  "Facets for smart: the pure grep-path parser, and goldens over the IO
   orchestrators on inputs that keep them on their local-only paths (a temp
   file, a text-only search, enrichment of non-source paths)."
  (:require [clojure.string :as str]
            [hive-knowledge.basic-tools.smart :as smart]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(hst/deftrifecta-from-schema parse-grep-file-paths-law
  hive-knowledge.basic-tools.smart/parse-grep-file-paths
  {:in          [:string {:gen/schema [:vector {:max 6} [:enum "src/a.clj:3:x" "src/b.clj:9:y"
                                                     "noslash:1:z" "" "src/a.clj:7:w"]]
                         :gen/fmap   #(str/join "\n" %)}]
   :out         [:vector :string]
   :rel         (fn [output out]
                  (= out (vec (distinct (keep #(when (str/includes? (first (str/split % #":" 2)) "/")
                                                 (first (str/split % #":" 2)))
                                              (remove str/blank? (str/split-lines output)))))))
   :golden-path "test/golden/basic_tools/smart/parse-grep-file-paths.edn"})

(deftest-golden local-orchestration
  "test/golden/basic_tools/smart/local.edn"
  (let [f (java.io.File/createTempFile "covf-smart" ".txt")]
    (spit f "line one\nline two\nline three\n")
    {:missing (smart/smart-read-file {:path "/nonexistent/covf/x.txt"})
     :read    (first (str/split-lines (smart/smart-read-file {:path (str f) :offset 1 :limit 1})))
     :grep    (smart/enrich-grep-results {:basic-output "x:1:y" :file-paths []})
     :glob    (smart/enrich-glob-results {:basic-output "a.txt" :file-paths ["a.txt"]})
     :search  (smart/code-search {:query "zzqq-covf-nonexistent" :path "src/hive_knowledge/broker" :type "text"})}))
