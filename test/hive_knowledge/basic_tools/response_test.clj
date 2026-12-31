(ns hive-knowledge.basic-tools.response-test
  "Facets for the pure carto response shapers."
  (:require [hive-knowledge.basic-tools.response :as resp]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(hst/deftrifecta-from-schema read-outline-law
  hive-knowledge.basic-tools.response/read-outline
  {:in          [:cat [:map [:forms [:vector {:max 4}
                                     [:map [:qn [:enum "a/f" "a/g" "b/h"]]
                                      [:callers [:vector {:max 3} [:enum "x" "y"]]]
                                      [:last-grounded [:int {:min 0 :max 600000}]]]]]
                       [:mode [:enum :auto :full]]]
                 [:map [:now-ms [:= 600000]]]]
   :out         [:maybe :map]
   :rel         (fn [[enr _] out]
                  (and (= (count (:forms enr)) (count (:outline out)) (:form-count out))
                       (= (:mode enr) (:mode out))
                       (every? #(pos? (:callers %)) (get-in out [:hints :top-risky]))))
   :golden-path "test/golden/basic_tools/response/read-outline.edn"})

(deftest-golden write-impact-shapes
  "test/golden/basic_tools/response/write-impact.edn"
  {:nil      (resp/write-impact nil)
   :empty    (resp/write-impact {:changed-forms []})
   :full     (resp/write-impact {:changed-forms ["a/f" "a/g"]
                                 :sig-changes {"a/f" {:old {:arities [1]} :new {:arities [1 2]}}
                                               "a/g" {:new {:arities []}}}
                                 :callers-meta [{:qn "b/h" :file "b.clj" :line 4} {:name "c/i"}]
                                 :warnings-queued? 1})
   :render-r (resp/render-read-section {:mode :auto})
   :render-w [(resp/render-write-section nil) (resp/render-write-section {:changed-forms ["a/f"]})]})
