(ns hive-knowledge.addon-contract-test
  "Contract test: hive-knowledge's three IAddon implementations conform to the
   standalone hive-addon schema layer.

   This is the concrete 'apply the Malli'd hive-addon to hive-knowledge' — the
   leaf's `hive-addon.schema/validate-addon` is run over each of this repo's
   real addon reifies (hive.knowledge, hive.roles, hive.done-archive), so any
   drift in their contract OUTPUTS (bad health status, malformed tool-def,
   wrong addon-type, non-qualified hook key, ...) fails the build. Exercises
   only the pure, non-mutating protocol methods — initialize!/shutdown! are
   not called."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-addon.protocol :as ap]
            [hive-addon.schema :as asch]
            [hive-dsl.result :as r]
            [hive-knowledge.init :as init]
            [hive-knowledge.role-addon :as role-addon]
            [hive-knowledge.done-archive-addon :as done-archive-addon]))

(defn- addons
  "The three IAddon reifies this repo contributes, freshly built (unregistered).
   make-addon-record is private — reached via its var."
  []
  {"hive.knowledge"    (#'init/make-addon-record)
   "hive.roles"        (role-addon/make-addon)
   "hive.done-archive" (done-archive-addon/make-addon)})

(deftest addons-reify-the-leaf-contract
  (testing "each addon satisfies the standalone hive-addon.protocol/IAddon"
    (doseq [[nm a] (addons)]
      (is (some? a)
          (str nm ": make-addon returned nil (leaf protocol not on classpath?)"))
      (is (ap/addon? a)
          (str nm ": does not satisfy hive-addon.protocol/IAddon")))))

(deftest addons-conform-to-schema
  (testing "each addon's contract outputs validate against hive-addon.schema"
    (doseq [[nm a] (addons)]
      (let [res (asch/validate-addon a)]
        (is (r/ok? res)
            (str nm ": violates the IAddon schema -> "
                 (pr-str (when (r/err? res) (dissoc res :value)))))))))

(deftest addon-ids-and-types-are-well-formed
  (let [as (addons)]
    (testing "addon-ids are exactly the three known, stable ids"
      (is (= #{"hive.knowledge" "hive.roles" "hive.done-archive"}
             (set (map ap/addon-id (vals as))))))
    (testing "each addon-type is a valid enum member"
      (doseq [[nm a] as]
        (is (r/ok? (asch/validate* asch/AddonType (ap/addon-type a)))
            (str nm ": addon-type not in " (pr-str asch/AddonType)))))))
