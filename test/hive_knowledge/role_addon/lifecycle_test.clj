(ns hive-knowledge.role-addon.lifecycle-test
  "Golden over the hive.roles IAddon lifecycle: the surface before init, after
   initialize!, on a second initialize!, and after shutdown!. Exercises the
   real addon with no host (register-role-type! is a soft-seam no-op), so the
   role subsystem singleton is built and dropped for real.

   The singleton is per JVM: the fixture drains it (initialize! + shutdown! on
   a throwaway addon) before and after each test so no state leaks in or out."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [hive-addon.protocol :as ap]
            [hive-addon.schema :as asch]
            [hive-dsl.result :as r]
            [hive-knowledge.role-addon :as role-addon]
            [hive-test.golden :as golden]))

(defn- drain-subsystem! []
  (let [a (role-addon/make-addon)]
    (ap/initialize! a {})
    (ap/shutdown! a)))

(use-fixtures :each
  (fn [t] (drain-subsystem!) (try (t) (finally (drain-subsystem!)))))

(defn- surface [a]
  {:health              (ap/health a)
   :role-subsystem-keys (some-> (role-addon/role-subsystem) keys sort vec)
   :composer?           (some? (role-addon/role-composer))})

(golden/deftest-golden role-addon-lifecycle-golden
  "test/golden/role_addon/lifecycle.edn"
  (let [a      (role-addon/make-addon)
        before (surface a)
        init1  (ap/initialize! a {})
        live   (surface a)
        init2  (ap/initialize! a {})
        stop   (ap/shutdown! a)
        after  (surface a)]
    {:addon-id     (ap/addon-id a)
     :addon-type   (ap/addon-type a)
     :capabilities (vec (sort (ap/capabilities a)))
     :hook-keys    (vec (sort (keys (ap/hooks a))))
     :tool-names   (mapv :name (ap/tools a))
     :schema-ext   (vec (sort (keys (get (ap/schema-extensions a) "agent"))))
     :before before :init1 init1 :live live :init2 init2 :shutdown stop :after after}))

(deftest spawn-overlay-is-identity-without-role-or-composer
  (is (= {:task "t"} (role-addon/spawn-overlay {:task "t"} {:request {}})))
  (is (= {:task "t"} (role-addon/spawn-overlay {:task "t"} {:request {:role "reviewer"}}))))

(deftest addon-conforms-to-leaf-schema-when-live
  (let [a (role-addon/make-addon)]
    (ap/initialize! a {})
    (is (r/ok? (asch/validate-addon a)))
    (is (= :ok (:status (ap/health a))))
    (ap/shutdown! a)))
