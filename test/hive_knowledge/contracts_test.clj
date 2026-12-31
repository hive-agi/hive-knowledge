(ns hive-knowledge.contracts-test
  "Trifectas for the FSM role-contract queries in `hive-knowledge.contracts`.

   Inputs come from the namespace's own `Contract` schema. `ContractQuery`
   builds a (contract, phase-id, tool) triple whose phase and tool are drawn
   from the contract itself, so every branch of `denied-reason` and
   `tool-allowed?` is reached (absent phase, immutable prohibition, phase
   denial, not allowed, allowed). Each :rel restates the docstring rules."
  (:require [clojure.test :refer [deftest is]]
            [hive-knowledge.contracts :as kc]
            [hive-schemas.test :as hst]
            [malli.core :as m]))

(def ^:private BoundedContract
  "kc/Contract for validation, generated through the namespace's size-bounded
   GenContract twin, so the public schemas carry no generator bounds."
  [:schema {:gen/schema @#'kc/GenContract} kc/Contract])

(def ^:private ContractQuery
  [:cat {:gen/schema [:tuple BoundedContract [:enum 0 1 2 9] [:enum 0 1 2 9]]
         :gen/fmap   (fn [[c pi ti]]
                       (let [ph   (get (:phases c) pi)
                             pool (vec (concat (:allowed-tools ph) (:denied-tools ph)
                                               (:immutable-prohibitions c) ["zz_unknown"]))]
                         [c (if ph (:id ph) :absent-phase) (get pool (mod ti (count pool)))]))}
   kc/Contract kc/PhaseId kc/ToolName])

(defn- phase-of [c pid] (first (filter #(= pid (:id %)) (:phases c))))

(defn- allowed-by-rules? [c pid tool]
  (let [ph (phase-of c pid)]
    (boolean (and ph
                  (contains? (:allowed-tools ph) tool)
                  (not (contains? (set (:denied-tools ph)) tool))
                  (not (contains? (set (:immutable-prohibitions c)) tool))))))

(hst/deftrifecta-from-schema tool-allowed-law
  hive-knowledge.contracts/tool-allowed?
  {:in          ContractQuery
   :out         [:maybe [:or [:= false] :string]]
   :rel         (fn [[c pid tool] out]
                  (if (allowed-by-rules? c pid tool)
                    (= tool out)
                    (not out)))
   :golden-path "test/golden/contracts/tool-allowed.edn"
   :num-tests   200})

(hst/deftrifecta-from-schema denied-reason-law
  hive-knowledge.contracts/denied-reason
  {:in          ContractQuery
   :out         [:maybe :string]
   :rel         (fn [[c pid tool] out]
                  (let [ph (phase-of c pid)]
                    (cond
                      (nil? ph) (= out (str "Phase :" (name pid) " not found in contract for role :"
                                            (name (:role c))))
                      (contains? (set (:immutable-prohibitions c)) tool)
                      (= out (str "Tool '" tool "' is in immutable prohibitions for role :" (name (:role c))))
                      (contains? (set (:denied-tools ph)) tool)
                      (= out (str "Tool '" tool "' is explicitly denied in phase :" (name pid)))
                      (not (contains? (:allowed-tools ph) tool))
                      (= out (str "Tool '" tool "' is not in allowed-tools for phase :" (name pid)))
                      :else (nil? out))))
   :golden-path "test/golden/contracts/denied-reason.edn"
   :num-tests   200})

(hst/deftrifecta-from-schema phase-ids-law
  hive-knowledge.contracts/phase-ids
  {:in          BoundedContract
   :out         [:vector kc/PhaseId]
   :rel         (fn [c out] (= out (map :id (:phases c))))
   :golden-path "test/golden/contracts/phase-ids.edn"
   :num-tests   100})

(def ^:private AnyContractish
  [:or BoundedContract [:map [:role :keyword]] :string :nil])

(hst/deftrifecta-from-schema validate-contract-law
  hive-knowledge.contracts/validate-contract
  {:in          AnyContractish
   :out         kc/ValidationResult
   :rel         (fn [x out]
                  (and (= (:valid? out) (m/validate kc/Contract x))
                       (= (nil? (:errors out)) (:valid? out))))
   :golden-path "test/golden/contracts/validate-contract.edn"
   :num-tests   150})

(hst/deftrifecta-from-schema valid-contract-law
  hive-knowledge.contracts/valid-contract?
  {:in          AnyContractish
   :out         :boolean
   :rel         (fn [x out] (= out (:valid? (kc/validate-contract x))))
   :golden-path "test/golden/contracts/valid-contract.edn"
   :num-tests   150})

(hst/deftrifecta-from-schema contract-for-role-law
  hive-knowledge.contracts/contract-for-role
  {:in          [:or kc/AgentRole :keyword]
   :out         [:maybe BoundedContract]
   :rel         (fn [role out]
                  (if (#{:coordinator :ling :child-ling} role)
                    (= role (:role out))
                    (nil? out)))
   :golden-path "test/golden/contracts/contract-for-role.edn"
   :num-tests   100})

(deftest get-phase-finds-by-id-or-nil
  (is (= :act (:id (kc/get-phase kc/ling-contract :act))))
  (is (nil? (kc/get-phase kc/ling-contract :nope)))
  (is (nil? (kc/get-phase nil :act))))

(deftest explain-contract-is-nil-only-for-valid-contracts
  (is (nil? (kc/explain-contract kc/child-ling-contract)))
  (is (seq (:errors (kc/explain-contract {:role :ling})))))

(deftest predefined-contracts-are-valid
  (is (every? kc/valid-contract? (vals kc/contracts))))
