(ns hive-knowledge.contracts-provider-test
  "hive-knowledge as the provider of the hive-contracts ports.

   `register-providers!` installs one record per port; the golden pins what
   the seam (hive-contracts.registry) answers through those records for pure,
   store-free inputs (qn parsing, form outline, compression, the kondo-types
   no-op). The registry's prior providers are restored after the test."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [hive-contracts.ports :as p]
            [hive-contracts.registry :as creg]
            [hive-knowledge.contracts-provider :as kp]
            [hive-test.golden :as golden]))

(def ^:private ports
  [:ICodeIntel :ICompressor :IGraphAlgos :IKondoTypes :IMemoryResolve :IMemoryAnchors :IStructural])

(use-fixtures :each
  (fn [t]
    (let [prior (into {} (keep (fn [k] (when (creg/registered? k) [k (creg/provider k)]))) ports)]
      (try (t)
           (finally
             (doseq [k ports]
               (if-let [impl (prior k)] (creg/register! k impl) (creg/unregister! k))))))))

(deftest registers-every-port
  (is (= (set ports) (kp/register-providers!)))
  (is (every? creg/registered? ports))
  (is (instance? hive_knowledge.contracts_provider.KnowledgeStructural (creg/provider :IStructural))))

(golden/deftest-golden provider-answers-golden
  "test/golden/contracts_provider/answers.edn"
  (do (kp/register-providers!)
      (let [outline (creg/file-outline "(ns x)\n(defn f [] 1)\n(def y 2)\n")]
        {:parse-qn        (mapv #(creg/parse-qn %) ["a.b/c" "hive-knowledge.init/init!"])
         :outline-ns      (:ns outline)
         :outline-forms   (mapv (juxt :name :type :line) (:forms outline))
         :compress        (creg/aggressive-filter "(defn f []\n  ;; note\n  1)\n" :clojure)
         :kondo-noop-keys (vec (sort (keys (p/emit-types! (kp/->KnowledgeKondoTypes)
                                                          "/nonexistent-hk00" {:dry-run? true}))))})))
