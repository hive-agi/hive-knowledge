(ns hive-knowledge.role-addon-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-contracts.role.ports :as rp]
            [hive-knowledge.role.composer :as composer]
            [hive-knowledge.role.tool-granter :as granter]
            [hive-knowledge.role-addon :as role-addon]))

(def ^:private test-composer
  (composer/default-role-composer
   {:router (reify rp/IModelRouter
              (resolve-model [_ _] nil)
              (model-tier [_ _] nil)
              (known-aliases [_] #{}))
    :granter (granter/make-profile-tool-granter)}))

(deftest spawn-overlay-forwards-role-tool-policy
  (with-redefs [role-addon/role-composer (constantly test-composer)]
    (let [opts {:task "Review the change"}
          ctx {:request {:role {:role/id :role/reviewer
                                :role/name "Reviewer"
                                :role/tools {:allow ["read_file" "carto"]
                                             :deny ["bash"]}}}}
          result (role-addon/spawn-overlay opts ctx)]
      (is (= ["read_file" "carto"] (:allowed-tools result)))
      (is (= ["bash"] (:disallowed-tools result)))
      (is (not (contains? result :tools)))
      (is (= "Review the change" (:task result))))))

(deftest spawn-overlay-omits-absent-tool-policy
  (with-redefs [role-addon/role-composer (constantly test-composer)]
    (doseq [role [{:role/id :role/unrestricted :role/name "Unrestricted"}
                  {:role/id :role/empty :role/name "Empty"
                   :role/tools {:allow [] :deny []}}]]
      (testing (:role/name role)
        (let [result (role-addon/spawn-overlay {:task "Review"}
                                                 {:request {:role role}})]
          (is (not (contains? result :allowed-tools)))
          (is (not (contains? result :disallowed-tools))))))))

(deftest spawn-overlay-forwards-deny-only-policy
  (with-redefs [role-addon/role-composer (constantly test-composer)]
    (let [result (role-addon/spawn-overlay {:task "Review"}
                                             {:request {:role {:role/id :role/deny-only
                                                              :role/name "Deny only"
                                                              :role/tools {:deny ["bash"]}}}})]
      (is (not (contains? result :allowed-tools)))
      (is (= ["bash"] (:disallowed-tools result))))))
