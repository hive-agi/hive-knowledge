;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.readiness-test
  "A deny whose prescribed alternative is not installed softens to a warn that
   asks for the install; a ready alternative, or one nobody can check, leaves
   the deny standing. Checkers are stubs registered through the open registry,
   never redefinitions of the shipped ones."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.test.check.generators :as gen]
            [hive-addon.protocol :as proto]
            [hive-guard.core.engine :as engine]
            [hive-guard.core.registry :as registry]
            [hive-guard.core.source :as source]
            [hive-knowledge.guard.addon :as ga]
            [hive-knowledge.guard.isolated-ledger :as il]
            [hive-knowledge.guard.readiness :as rd]
            [hive-test.trifecta :refer [deftrifecta]]))

(use-fixtures :each
  il/isolated-ledger
  (fn [f]
    (let [snapshot (mapv registry/projection (registry/harnesses))]
      (try (f)
           (finally
             (registry/clear!)
             (run! registry/register! snapshot))))))

;;; ===========================================================================
;;; Stubs
;;; ===========================================================================

(defn- stub-checker
  "A checker answering from `table` (arg -> Readiness | nil)."
  [table]
  (fn [arg _opts] (get table arg)))

(def ^:private registry
  {:stub (stub-checker {"ok"   {:ready? true  :install "-"}
                        "gone" {:ready? false :install "apt install gone"}
                        "dunno" nil})
   :boom (fn [_ _] (throw (ex-info "checker exploded" {})))})

(def ^:private deny-d
  {:guard/verdict :deny :guard/reason "use the tier" :guard/rule-id :t/deny
   :guard/citations ["20260529133309-1805d6d4"] :guard/enforcing? true})

(defn- rule [id verdict requires]
  (cond-> {:rule/id id :rule/phases #{:pre-tool}
           :rule/match {:match/tool ["Bash"]}
           :rule/verdict verdict :rule/reason (str "reason " (name id))}
    requires (assoc :rule/requires requires)))

(def ^:private event {:guard/phase :pre-tool :guard/harness :mcp :tool/name "Bash"})

;;; ===========================================================================
;;; Pure core
;;; ===========================================================================

(deftrifecta soften-is-a-deny-only-downgrade
  hive-knowledge.guard.readiness/soften
  {:golden-path "test/golden/guard/readiness-soften.edn"
   :apply? true
   :cases {:deny-missing [deny-d [{:requirement [:bin "cargo"] :ready? false
                                   :install "rustup default stable"}]]
           :deny-none    [deny-d []]
           :warn-missing [{:guard/verdict :warn :guard/reason "w"}
                          [{:requirement [:bin "cargo"] :ready? false :install "x"}]]}
   :gen (gen/tuple (gen/elements [deny-d {:guard/verdict :allow}
                                  {:guard/verdict :ask :guard/reason "a"}])
                   (gen/vector (gen/hash-map :requirement (gen/return [:bin "x"])
                                             :ready? (gen/return false)
                                             :install gen/string-alphanumeric)
                               0 3))
   ;; never stronger than the input, and only a deny ever changes
   :pred (fn [d] (contains? #{:allow :warn :ask :deny} (:guard/verdict d)))
   :num-tests 50
   :mutations [["always-warn" (fn [d _] (assoc d :guard/verdict :warn))]
               ["never-softens" (fn [d _] d)]
               ["drops-install" (fn [d m] (if (and (= :deny (:guard/verdict d)) (seq m))
                                            (assoc d :guard/verdict :warn) d))]]})

(deftest check-answers-a-result-for-every-shape
  (is (= {:ok {:ready? true :install "-" :requirement [:stub "ok"]}}
         (rd/check registry [:stub "ok"])))
  (testing "an :install opt overrides the checker's hint"
    (is (= "brew install gone"
           (get-in (rd/check registry [:stub "gone" {:install "brew install gone"}])
                   [:ok :install]))))
  (is (= :readiness/unknown       (:error (rd/check registry [:stub "dunno"]))))
  (is (= :readiness/unknown-kind  (:error (rd/check registry [:nope "x"]))))
  (is (= :readiness/malformed     (:error (rd/check registry [:stub]))))
  (is (= :readiness/malformed     (:error (rd/check registry "cargo"))))
  (is (= :readiness/checker-failed (:error (rd/check registry [:boom "x"])))))

(deftest soften-unready-ready-vs-not-ready-vs-unknown
  (let [decide (fn [rules ev] (engine/decide rules ev))]
    (testing "ready -> the deny stays"
      (let [rules [(rule :t/deny :deny [[:stub "ok"]])]]
        (is (= :deny (:guard/verdict (rd/soften-unready rules registry (decide rules event)
                                                        event decide))))))
    (testing "not ready -> warn naming the install"
      (let [rules [(rule :t/deny :deny [[:stub "ok"] [:stub "gone"]])]
            d     (rd/soften-unready rules registry (decide rules event) event decide)]
        (is (= :warn (:guard/verdict d)))
        (is (= :deny (:guard/softened-from d)))
        (is (= [[:stub "gone"]] (:guard/unready d)))
        (is (= :t/deny (:guard/rule-id d)))
        (is (str/includes? (:guard/reason d) "reason deny"))
        (is (str/includes? (:guard/reason d) "Ask the user to install"))
        (is (str/includes? (:guard/reason d) "stub gone: apt install gone") "names the install command")))
    (testing "unknown kind, nil answer, or a throwing checker -> the deny stays"
      (doseq [req [[:nope "x"] [:stub "dunno"] [:boom "x"] [:stub]]]
        (let [rules [(rule :t/deny :deny [req])]]
          (is (= :deny (:guard/verdict (rd/soften-unready rules registry (decide rules event)
                                                          event decide)))
              (pr-str req)))))
    (testing "a second matching deny whose alternative IS ready still refuses"
      (let [rules [(rule :t/a :deny [[:stub "gone"]]) (rule :t/b :deny nil)]]
        (is (= :deny (:guard/verdict (rd/soften-unready rules registry (decide rules event)
                                                        event decide))))))
    (testing "two unready denies both soften"
      (let [rules [(rule :t/a :deny [[:stub "gone"]]) (rule :t/b :deny [[:stub "gone"]])]
            d     (rd/soften-unready rules registry (decide rules event) event decide)]
        (is (= :warn (:guard/verdict d)))))))

(deftest bin-checker-reads-the-injected-path
  (let [c (rd/make-bin-checker (constantly "/nonexistent-dir:/bin"))]
    (is (true?  (:ready? (c "sh" {}))))
    (is (false? (:ready? (c "definitely-not-a-binary-k7" {}))))
    (is (false? (:ready? (c "/bin/sh" {}))) "a path is not a bin name")))

(deftest carto-tier-checker-is-soft
  (testing "no hive-carto port -> cannot say"
    (is (nil? ((rd/make-carto-tier-checker (constantly nil)) "rs" {}))))
  (testing "no tier claims the extension -> not ready"
    (is (false? (:ready? ((rd/make-carto-tier-checker
                           (constantly {:tier-for (constantly nil) :probe (constantly true)}))
                          "rs" {})))))
  (testing "the tier's probe decides"
    (let [mk (fn [avail] (rd/make-carto-tier-checker
                          (constantly {:tier-for (constantly ::tier) :probe (constantly avail)})))]
      (is (true?  (:ready? ((mk true) "rs" {}))))
      (is (false? (:ready? ((mk false) "rs" {}))))
      (is (nil?   ((mk nil) "rs" {})) "a tier that cannot index says nothing"))))

;;; ===========================================================================
;;; The addon seam: apply-mode softens before the mode is applied
;;; ===========================================================================

(defn- with-addon [rules f]
  (let [a (ga/make-addon)]
    (try
      (proto/initialize! a {:sources [(source/make-inline-source :source/test rules)]
                            :mode :enforce :ledger-path false})
      (f)
      (finally (proto/shutdown! a)))))

(defn- bash [] {:tool "Bash" :input {:command "ls"}})

(deftest decide-softens-a-deny-through-the-open-registry
  (let [rules [(rule :t/deny :deny [[:k7/stub "gone"]])]]
    (try
      (testing "unknown kind (nothing registered) -> the deny stands"
        (with-addon rules #(is (= :deny (:guard/verdict (ga/decide :mcp (bash)))))))
      (testing "a registered kind (OCP) whose answer is not ready -> warn"
        (is (= :k7/stub (ga/register-readiness! :k7/stub (stub-checker
                                                          {"gone" {:ready? false
                                                                   :install "apt install gone"}}))))
        (is (contains? (ga/readiness-kinds) :k7/stub))
        (with-addon rules
          #(let [d (ga/decide :mcp (bash))]
             (is (= :warn (:guard/verdict d)))
             (is (str/includes? (:guard/reason d) "apt install gone")))))
      (testing "ready -> the deny stays"
        (ga/register-readiness! :k7/stub (stub-checker {"gone" {:ready? true}}))
        (with-addon rules #(is (= :deny (:guard/verdict (ga/decide :mcp (bash)))))))
      (finally (ga/unregister-readiness! :k7/stub)))
    (is (not (contains? (ga/readiness-kinds) :k7/stub)))))

(deftest shipped-kinds-are-registered
  (is (every? (ga/readiness-kinds) [:bin :carto/tier])))
