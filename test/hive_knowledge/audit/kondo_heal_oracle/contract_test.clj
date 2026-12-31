(ns hive-knowledge.audit.kondo-heal-oracle.contract-test
  "Facets for the oracle's pure parts: `target-for` (arglist shape ->
   :lint-as target) and `ancestor-heads` over fixed source text."
  (:require [hive-knowledge.audit.kondo-heal-oracle :as o]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(hst/deftrifecta-from-schema target-for-law
  hive-knowledge.audit.kondo-heal-oracle/target-for
  {:in          [:cat [:enum "my.ns/defthing" "my.ns/deftest-ish" "my.ns/with-x" "my.ns/foo"
                       "clojure.core.logic/fresh"]
                 [:vector {:min 1 :max 2}
                  [:vector {:min 1 :max 2} [:or [:enum 'name 'x] [:vector [:enum 'a 'b]]]]]]
   :out         [:maybe :string]
   :rel         (fn [[qn arglists] out]
                  (let [arg1 (ffirst arglists)]
                    (cond
                      (= qn "clojure.core.logic/fresh") (= out "clojure.core/fn")
                      (and (= qn "my.ns/deftest-ish") (symbol? arg1)) (= out "clojure.test/deftest")
                      (and (= qn "my.ns/defthing") (symbol? arg1)) (= out "clojure.core/defn")
                      (vector? arg1) (= out "clojure.core/let")
                      :else (nil? out))))
   :golden-path "test/golden/audit/kondo_heal_oracle/target-for.edn"})

(def ^:private src
  "(ns demo)\n(defn f [x]\n  (let [y (inc x)]\n    (when y\n      (foo y))))\n")

(deftest-golden ancestor-heads-over-fixed-source
  "test/golden/audit/kondo_heal_oracle/ancestor-heads.edn"
  {:inner (o/ancestor-heads src 5 12)
   :let   (o/ancestor-heads src 3 9)
   :top   (o/ancestor-heads src 1 2)
   :kinds (mapv (comp :adt/variant o/macro-oracle)
                ["clojure.core/when" "hive-dsl.adt/defadt" "no.such/macro"])})
