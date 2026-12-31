(ns hive-knowledge.guard.isolated-ledger-test
  "The shared ledger fixture (GUARD-TEST-REAL-LEDGER): it redirects an addon
   booted without `:ledger-path`, and its check on the real file fails when a
   test rule lands there. The \"real\" file in the detector tests is a temp
   file; nothing here touches ~/.config."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :as t :refer [deftest is testing use-fixtures]]
            [hive-addon.protocol :as proto]
            [hive-guard.core.source :as source]
            [hive-knowledge.guard.addon :as ga]
            [hive-knowledge.guard.isolated-ledger :as il]))

(use-fixtures :each il/isolated-ledger)

(def ^:private deny-rm
  {:rule/id      :t/deny-rm
   :rule/phases  #{:pre-tool}
   :rule/match   {:match/tool ["Bash"] :match/input-pattern "rm -rf"}
   :rule/verdict :deny
   :rule/reason  "test"})

(defn- temp-file [label]
  (doto (java.io.File/createTempFile (str "isolated-ledger-" label) ".ednl")
    (.deleteOnExit)))

(defn- outcomes
  "Run `fixture` over `body` and return the :type of every assertion the
   fixture itself reported, without reporting them to the enclosing test."
  [fixture body]
  (let [seen (atom [])]
    (binding [t/report (fn [m] (swap! seen conj (:type m)))]
      (fixture body))
    @seen))

(deftest test-rule-ids-are-told-from-production-ones
  (is (il/test-rule-id? :t/deny-sed))
  (is (il/test-rule-id? :guard/test-deny-bash))
  (is (not (il/test-rule-id? :guard/carto-first-shell-search)))
  (is (not (il/test-rule-id? nil)))
  (is (not (il/test-rule-id? "t/deny"))))

(deftest only-appended-test-lines-are-reported
  (let [f (temp-file "appended")
        p (.getPath f)]
    (spit p "{:rule-id :t/deny-old}\n")
    (let [offset (.length f)]
      (spit p (str "{:rule-id :guard/carto-first-shell-search}\n"
                   "{:rule-id :t/deny-new}\n"
                   "{:rule-id :guard/tru")
            :append true)
      (is (= ["{:rule-id :t/deny-new}"] (il/test-lines-appended p offset))
          "the pre-existing test line, the production line and a torn line are not reported"))
    (is (= [] (il/test-lines-appended (str p ".absent") 0)))))

(deftest the-check-fails-when-a-test-rule-reaches-the-guarded-file
  (let [p (.getPath (temp-file "guarded"))]
    (testing "a production line appended meanwhile (the live server) passes"
      (is (= [:pass]
             (outcomes (il/isolated-ledger* p)
                       #(spit p "{:rule-id :guard/carto-first-shell-search}\n" :append true)))))
    (testing "a test rule appended meanwhile fails"
      (is (= [:fail]
             (outcomes (il/isolated-ledger* p)
                       #(spit p "{:rule-id :t/deny-rm}\n" :append true)))))))

(deftest an-addon-booted-without-a-ledger-path-writes-to-the-temp-default
  (let [a (ga/make-addon)]
    (try
      (proto/initialize! a {:sources [(source/make-inline-source :source/test [deny-rm])]
                            :mode :enforce})
      (let [path (:ledger-path (ga/status))]
        (is (= ga/*default-ledger-path* path) "absent :ledger-path takes the bound default")
        (is (not= il/real-ledger-path path))
        (is (ga/denied? (ga/decide :mcp {:tool "Bash" :input {:command "rm -rf /"}})))
        (proto/shutdown! a)
        (is (str/includes? (slurp path) ":t/deny-rm") "the refusal landed in the temp ledger"))
      (finally (proto/shutdown! a)))))

(deftest the-real-default-is-the-users-config-file
  (is (= (str (System/getProperty "user.home") "/.config/hive-mcp/guard-ledger.ednl")
         il/real-ledger-path))
  (is (not= il/real-ledger-path ga/*default-ledger-path*)
      "inside the fixture the default is rebound")
  (is (not (.exists (io/file ga/*default-ledger-path*)))
      "nothing has opened the temp ledger yet"))
