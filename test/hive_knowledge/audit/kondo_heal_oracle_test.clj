(ns hive-knowledge.audit.kondo-heal-oracle-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.audit.kondo-heal-oracle :as o]))

(def ^:private fixture-src
  "A source the oracle resolves without any repo file: a refer-ed macro and an
   alias-qualified one, at fixed rows."
  (str "(ns fixture.heal\n"
       "  (:require [uncomplicate.commons.core :refer [with-release]]\n"
       "            [hive-cppb.core :as cppb]))\n"
       "\n"
       "(defn f []\n"
       "  (with-release [x (g)]\n"
       "    x))\n"
       "\n"
       "(cppb/defpromoter promote-x\n"
       "  [m] m)\n"))

(deftest ancestor-heads-innermost-first
  (let [src "(ns x)\n(foo/bar [q]\n  (baz q))"]
    ;; q of the binding vector [q] sits at row 2 col 11
    (is (= 'foo/bar (first (o/ancestor-heads src 2 11))))))

(deftest target-for-rules
  (testing "curated override wins"
    (is (= "clojure.core/let"
           (o/target-for "uncomplicate.commons.core/with-release" '([bindings & body])))))
  (testing "def* whose first param is a name symbol -> defn"
    (is (= "clojure.core/defn"
           (o/target-for "some.ns/defthing" '([name docstring args & body])))))
  (testing "leading binding vector -> let"
    (is (= "clojure.core/let"
           (o/target-for "some.ns/with-thing" '([[a b] & body])))))
  (testing "no rule -> nil"
    (is (nil? (o/target-for "some.ns/whatever" '([x y]))))))

(deftest live-resolve-enclosing
  (let [f (doto (java.io.File/createTempFile "kondo-heal-oracle" ".clj") .deleteOnExit)]
    (spit f fixture-src)
    (testing "with-release binding local"
      (is (= "uncomplicate.commons.core/with-release"
             (o/resolve-enclosing {:filename (str f) :row 6 :col 18}))))
    (testing "cppb defpromoter name position"
      (is (= "hive-cppb.core/defpromoter"
             (o/resolve-enclosing {:filename (str f) :row 9 :col 19}))))))

(deftest live-macro-oracle
  (is (= "clojure.core/let"  (:target-qn (o/macro-oracle "uncomplicate.commons.core/with-release"))))
  (is (= "clojure.core/fn"   (:target-qn (o/macro-oracle "clojure.core.logic/fresh"))))
  (is (= "clojure.core/defn" (:target-qn (o/macro-oracle "hive-cppb.core/defpromoter"))))
  (is (= :macro-kind/generative (:adt/variant (o/macro-oracle "hive-dsl.adt/defadt"))))
  (is (= :macro-kind/unknown    (:adt/variant (o/macro-oracle "clojure.core/let")))))
