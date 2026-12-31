(ns hive-knowledge.guard.ask-yes-hook-test
  "The yes hook: a rule is told of the operator's yes to its ask (and only
   then), which is how :guard/spawn-model-policy remembers an approved
   (provider, model, role). No redefinition: the hook and the consent are
   values passed in."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-dsl.result :as r]
            [hive-knowledge.guard.ask :as ask]
            [hive-knowledge.host.cloak :as consent]
            [hive-spi.guard.decision :as gd]
            [hive-knowledge.guard.consent-stub :as stub]))

(def rule :guard/test-yes-hook)

(use-fixtures :each (fn [t] (ask/clear-asks!) (ask/unregister-yes-hook! rule) (t)
                      (ask/clear-asks!) (ask/unregister-yes-hook! rule)))

(defn- answering [answer]
  (stub/asker :stub (fn [_] (case answer
                                       :yes (r/ok :granted)
                                       :no  (r/err :seal/denied {:message "declined"})))))

(def decision (gd/ask "spawn model outside policy" {:guard/rule-id rule}))

(def floor-event {:guard/harness :mcp :guard/phase :pre-tool :session/id "s-floor"
                  :tool/name "agent" :tool/input {:command "spawn" :model "kimi-k2.6"}})

(def native-event (assoc floor-event :guard/harness :claude-code :session/id "s-native"
                         :tool/name "mcp__hive__agent"))

(defn- recorder []
  (let [calls (atom [])]
    [calls (fn [event sessions now] (swap! calls conj [(:session/id event) sessions now]))]))

(deftest a-consent-yes-tells-the-rule-and-allows
  (let [[calls f] (recorder)]
    (ask/register-yes-hook! rule f)
    (let [d (ask/resolve-ask decision floor-event {:consent (answering :yes) :now 10})]
      (is (= :allow (:guard/verdict d)))
      (is (= [["s-floor" [] 10]] @calls)))))

(deftest a-no-tells-nothing-and-runs-nothing
  (let [[calls f] (recorder)]
    (ask/register-yes-hook! rule f)
    (let [d (ask/resolve-ask decision floor-event {:consent (answering :no) :now 10})]
      (is (= :deny (:guard/verdict d)) "reject or timeout: the spawn does not run")
      (is (re-find #"did not allow it" (:guard/reason d)))
      (is (empty? @calls)))
    (testing "no channel at all is a no"
      (is (= :deny (:guard/verdict (ask/resolve-ask decision floor-event {:now 11}))))
      (is (empty? @calls)))))

(deftest a-native-prompt-never-tells-the-yes-hook
  ;; A native record is no proof a person answered (review
  ;; 20261204195452-7e756fa9): it allows nothing and tells no yes hook.
  (let [[calls f] (recorder)]
    (ask/register-yes-hook! rule f)
    (is (= :ask (:guard/verdict (ask/resolve-ask decision native-event {:consent (answering :no) :now 1}))))
    (is (empty? @calls) "the prompt alone approves nothing")
    (testing "another session's floor call is not that prompt's yes (review step 3)"
      (is (= :deny (:guard/verdict (ask/resolve-ask decision floor-event {:consent (answering :no) :now 2}))))
      (is (empty? @calls)))
    (ask/resolve-ask decision native-event {:consent (answering :no) :now 3})
    (is (= :deny (:guard/verdict (ask/resolve-ask decision (assoc floor-event :session/id "s-native")
                                                  {:consent (answering :no) :now 4})))
        "the prompted session's own floor call is asked; the operator said no")
    (is (= [] @calls) "the yes hook is never told of a native record")))

(deftest a-throwing-hook-does-not-change-the-answer
  (ask/register-yes-hook! rule (fn [& _] (throw (ex-info "boom" {}))))
  (is (= :allow (:guard/verdict (ask/resolve-ask decision floor-event {:consent (answering :yes) :now 1})))))

(deftest a-hook-throwing-an-error-does-not-change-the-answer
  (ask/register-yes-hook! rule (fn [& _] (throw (AssertionError. "boom"))))
  (is (= :allow (:guard/verdict (ask/resolve-ask decision floor-event {:consent (answering :yes) :now 1})))))

(deftest other-rules-are-not-told
  (let [[calls f] (recorder)]
    (ask/register-yes-hook! rule f)
    (ask/resolve-ask (gd/ask "x" {:guard/rule-id :guard/other}) floor-event {:consent (answering :yes) :now 1})
    (is (empty? @calls))))
