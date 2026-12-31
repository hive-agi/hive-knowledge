(ns hive-knowledge.agent.loop-context-contract-test
  "Golden over the default IContextStrategy. hive-agent is not on this
   repo's test classpath, so the strategy runs its documented fallbacks:
   messages pass through, nothing is crystallized, tokens are chars/4."
  (:require [hive-knowledge.agent.loop-context :as lc]
            [hive-test.golden :refer [deftest-golden]]))

(deftest-golden kg-compress-strategy-fallback-golden
  "test/golden/agent/loop-context-fallback.edn"
  (let [s (lc/make-kg-compress-strategy {:token-budget 100})]
    {:strategy?     [(lc/context-strategy? s)
                     (lc/context-strategy? (lc/make-kg-compress-strategy))
                     (lc/context-strategy? {})
                     (lc/context-strategy? nil)]
     :prepare       (lc/prepare-context s {:turn 1 :messages [{:role "user" :content "hi"}]} nil)
     :crystallize   (lc/crystallize-round s {:turn 1 :response {:role "assistant"}} nil)
     :tokens-string (lc/estimate-tokens s "abcdefghij")
     :tokens-msgs   (lc/estimate-tokens s [{:content "abcd"} {:content "efgh"}])}))
