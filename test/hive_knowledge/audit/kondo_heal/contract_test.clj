(ns hive-knowledge.audit.kondo-heal.contract-test
  "Facets for the pure kondo-heal planner: the :lint-as synthesis law and a
   golden over `plan` with both ports stubbed."
  (:require [hive-knowledge.audit.kondo-heal :as kh]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(hst/deftrifecta-from-schema lint-as-config-law
  hive-knowledge.audit.kondo-heal/->lint-as-config
  {:in          [:map [:lint-as [:map-of [:enum "a/m1" "b/m2" "c/m3"]
                                 [:enum "clojure.core/let" "clojure.core/defn"]]]]
   :out         [:map [:lint-as {:optional true} [:map-of :symbol :symbol]]]
   :rel         (fn [in out]
                  (if (seq (:lint-as in))
                    (= (:lint-as out)
                       (into {} (map (fn [[k v]] [(symbol k) (symbol v)])) (:lint-as in)))
                    (= {} out)))
   :golden-path "test/golden/audit/kondo_heal/lint-as-config.edn"})

(def ^:private stub-ports
  {:resolve-enclosing (fn [{:keys [row]}]
                        (case row 1 "my.dsl/with-thing" 2 "my.dsl/defthing" 3 "my.dsl/mystery" nil))
   :macro-oracle      (fn [head]
                        (case head
                          "my.dsl/with-thing" (kh/macro-kind :macro-kind/binding {:target-qn "clojure.core/let"})
                          "my.dsl/defthing"   (kh/macro-kind :macro-kind/generative {})
                          (kh/macro-kind :macro-kind/unknown {})))})

(def ^:private findings
  [{:type :invalid-arity :row 9 :filename "a.clj"}
   {:type :unresolved-symbol :row 1 :filename "a.clj"}
   {:type :unresolved-symbol :row 2 :filename "a.clj"}
   {:type "unresolved-symbol" :row 3 :filename "a.clj"}
   {:type :unresolved-symbol :row 4 :filename "a.clj"}
   {:type :unused-binding :row 5 :filename "a.clj"}])

(deftest-golden plan-over-stub-ports
  "test/golden/audit/kondo_heal/plan.edn"
  (let [p (kh/plan (kh/default-classifiers stub-ports) findings)]
    {:plan   (into {} p)
     :config (kh/->lint-as-config p)
     :one    (kh/classify-one (kh/default-classifiers stub-ports) (first findings))}))
