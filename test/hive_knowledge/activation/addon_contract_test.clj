(ns hive-knowledge.activation.addon-contract-test
  "Golden over the addon provider: total on a dry registry, pins only (the
   frontier is stashed for the block emitter, never returned on this key)."
  (:require [clojure.test :refer [use-fixtures]]
            [hive-knowledge.activation.addon :as addon]
            [hive-knowledge.activation.block :as block]
            [hive-knowledge.activation.engine :as engine]
            [hive-knowledge.activation.registry :as reg]
            [hive-knowledge.activation.resolver :as resolver]
            [hive-test.golden :refer [deftest-golden]]))

(defmethod resolver/resolve-ids ::fixed
  [goal limit]
  (vec (take limit (:ids goal))))

(use-fixtures :each
  (fn [t] (reg/clear!) (engine/reset-state!) (block/reset!) (t)
    (reg/clear!) (engine/reset-state!) (block/reset!)))

(deftest-golden provider-golden
  "test/golden/activation/addon-provider.edn"
  (let [dry (addon/provider {:tool-name "code" :cues #{} :caller-id "c"})
        _   (reg/register! {:id :r :when {:cues #{"x"}}
                            :then {:goal {:kind ::fixed :ids ["m1" "m2"]}}})
        hit (addon/provider {:tool-name "code" :cues #{"x"} :caller-id "c"})
        nil-ctx (addon/provider nil)]
    {:extension-key addon/extension-key
     :dry dry
     :hit (update hit :pins (comp vec sort))
     :nil-ctx nil-ctx}))
