(ns hive-knowledge.basic-tools.format-test
  "Schema-driven facets for the pure smart-tool formatters."
  (:require [clojure.string :as str]
            [hive-knowledge.basic-tools.format :as fmt]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(hst/deftrifecta-from-schema file-brief-law
  hive-knowledge.basic-tools.format/format-file-brief
  {:in          [:map [:ns [:maybe [:enum "a.core" "b"]]]
                 [:summary [:map [:total-forms [:int {:min 0 :max 9}]]
                            [:defn-count [:int {:min 0 :max 3}]]
                            [:def-count [:int {:min 0 :max 3}]]
                            [:protocol-count [:int {:min 0 :max 2}]]]]]
   :out         :string
   :rel         (fn [{:keys [ns summary]} out]
                  (and (str/starts-with? out (str "ns: " (or ns "?") ", " (:total-forms summary) " forms"))
                       (= (pos? (:defn-count summary)) (str/includes? out " defn"))))
   :golden-path "test/golden/basic_tools/format/file-brief.edn"})

(hst/deftrifecta-from-schema merge-and-rank-law
  hive-knowledge.basic-tools.format/merge-and-rank
  {:in          [:cat [:map-of [:enum :semantic :text :kg]
                       [:vector {:max 4} [:map [:id [:enum "a" "b" "c"]]
                                          [:score [:double {:min 0.0 :max 1.0}]]]]]
                 [:int {:min 1 :max 5}]]
   :out         [:vector [:map [:final-score number?] [:source :keyword]]]
   :rel         (fn [[sources limit] out]
                  (and (<= (count out) limit)
                       (= (count out) (min limit (count (distinct (mapcat #(map :id %) (vals sources))))))
                       (apply >= (map :final-score (cons {:final-score 1.0} out)))))
   :golden-path "test/golden/basic_tools/format/merge-and-rank.edn"})

(deftest-golden section-formatters
  "test/golden/basic_tools/format/sections.edn"
  {:outline    (fmt/format-outline-section
                {:ns "demo" :summary {:total-forms 2 :defn-count 1 :def-count 1 :max-nesting 3}
                 :forms [{:name "f" :type :defn :line 3 :arglists ['[x]] :docstring "Does f.\nMore."}
                         {:name "k" :type :def :line 9}]})
   :provenance [(fmt/format-provenance-section [])
                (fmt/format-provenance-section [{:date "2026-10-21" :content "edit f\nbody" :file "a.clj"}
                                                {:content "x"}])]
   :context    [(fmt/format-context-section [])
                (fmt/format-context-section [{:id "1" :type :decision :content "use malli"}
                                             {:id "2" :content "untyped"}])]
   :grep       (fmt/format-grep-enrichment [{:file "src/a/b.clj" :brief "ns: a.b, 1 forms"
                                             :kg-entries [{:type :axiom :content "DIP"}]}])
   :glob       [(fmt/format-glob-enrichment []) (fmt/format-glob-enrichment [{:file "x.clj"}])]
   :results    [(fmt/format-code-search-results [])
                (fmt/format-code-search-results [{:id "a" :score 0.5 :source :text :file "f.clj" :line 2 :preview "p"}])]})
