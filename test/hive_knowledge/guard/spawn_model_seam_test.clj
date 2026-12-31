(ns hive-knowledge.guard.spawn-model-seam-test
  ":guard/spawn-model-policy through the real `decide` seam: a frontier spawn
   passes with no ask, an off-policy batch asks the operator ONCE and a yes is
   remembered, a no runs nothing and names the allowed alternatives.

   Needs hive-guard with `hive-guard.spawn-model` on the classpath; on an
   older hive-guard the test reports that and asserts nothing. Ports are
   values (`sm/set-ports!`, the addon's :sources/:ask/:clock config): nothing
   is redefined."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.protocol :as proto]
            [hive-dsl.result :as r]
            [hive-knowledge.guard.addon :as ga]
            [hive-knowledge.guard.ask :as ask]
            [hive-knowledge.host.cloak :as consent]
            [hive-spi.guard.ports :as gp]
            [hive-knowledge.guard.consent-stub :as stub]))

(def ^:private sm-ns 'hive-guard.spawn-model)

(defn- available? []
  (and (some? (io/resource "hive_guard/model_matrix.edn"))
       (some? (io/resource "hive_guard/rules/spawn_model.edn"))
       (try (require sm-ns) true (catch Throwable _ false))))

(defn- sm [sym] (some-> (ns-resolve sm-ns sym) deref))

(defn- resource-edn [path]
  (some-> (io/resource path) slurp (->> (edn/read-string {:readers {'inst #'clojure.instant/read-instant-date}}))))

(use-fixtures :each (fn [t] (ask/clear-asks!)
                      (when (available?) ((sm 'set-ports!) nil)
                            ((some-> (ns-resolve 'hive-guard.spawn-model.grants 'clear!) deref)))
                      (t) (ask/clear-asks!)))

(defn- mount! [answer asked now]
  (let [rules (resource-edn "hive_guard/rules/spawn_model.edn")
        src   (reify gp/IGuardRuleSource
                (source-id [_] :test/spawn-model)
                (load-rules [_] rules))
        addon (ga/make-addon)]
    (binding [ga/*default-ledger-path* false]
      (proto/initialize! addon {:sources [src] :mode :enforce :ledger-path false
                                :clock (constantly now)
                                :ask {:consent (stub/asker :stub (fn [_] (swap! asked inc) answer))}}))
    addon))

(defn- call [input]
  (ga/decide :mcp {:tool "agent" :input input :session-id "sess-1" :agent-id "coordinator:abc"}))

(deftest spawn-model-policy-through-decide
  (if-not (available?)
    (println "SKIP: hive-guard.spawn-model is not on the classpath (hive-guard < the spawn-model release)")
    (let [base  (resource-edn "hive_guard/model_matrix.edn")
          now   (+ (inst-ms (:matrix/updated-at base)) 86400000)
          _     ((sm 'set-ports!) {:matrix (constantly {:matrix base})
                                   :config (constantly {:ling-default {:provider "anthropic" :model "claude-opus-5-6"}})
                                   :now    (constantly now)})
          _     ((sm 'install!) requiring-resolve)
          batch {:command "batch-spawn" :operations [{:model "claude-haiku-5-5"} {:model "claude-haiku-5-5"}]}]
      (testing "yes: frontier passes, a batch asks once, the approval is remembered"
        (let [asked (atom 0) addon (mount! (r/ok :granted) asked now)]
          (try
            (is (= 1 (ga/rule-count)))
            (is (= :allow (:guard/verdict (call {:command "spawn" :model "claude-opus-5-6"}))))
            (is (zero? @asked) "no ask for the frontier")
            (is (= :allow (:guard/verdict (call batch))))
            (is (= 1 @asked) "two lings, one ask")
            (is (= :allow (:guard/verdict (call batch))))
            (is (= 1 @asked) "remembered: no second ask")
            (finally (proto/shutdown! addon)))))
      (testing "no or timeout: nothing runs, and the caller gets the reason and the alternatives"
        (let [asked (atom 0) addon (mount! (r/err :seal/denied {:message "the operator did not allow a guard ask: no answer from dialog, desktop"})
                                 asked now)]
          (try
            (let [d (call {:command "spawn" :model "kimi-k2.6"})]
              (is (= :deny (:guard/verdict d)))
              (is (= 1 @asked))
              (doseq [s ["provider kimi" "model kimi-k2.6" "billing usage" "role work"
                         "anthropic:claude-opus-5-6" "did not allow it: timeout"]]
                (is (str/includes? (:guard/reason d) s) s)))
            (finally (proto/shutdown! addon))))))))
