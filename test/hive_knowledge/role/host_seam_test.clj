(ns hive-knowledge.role.host-seam-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-addon.host :as host]
            [hive-knowledge.host.role-addon :as role-host]
            [hive-test.trifecta :refer [deftrifecta]]))

(defn- call-soft [f x] (f x))

(deftrifecta soft-host-call-law
  hive-knowledge.role.host-seam-test/call-soft
  {:apply? true
   :cases {:stub [(host/soft 'clojure.core/inc) 2]}
   :golden-path "test/golden/role/host-seam.edn"
   :gen (gen/tuple (gen/return (host/soft 'clojure.core/inc)) gen/int)
   :pred number?
   :num-tests 20
   :mutations [["constant" (fn [_ _] nil)]]})

(deftest stub-host-and-absence
  (let [ns-obj (the-ns 'hive-knowledge.role.host-seam-test)
        f (host/soft 'hive-knowledge.role.host-seam-test/stub-host)]
    (try
      (is (= :host/absent (:error (f 2))))
      (intern ns-obj 'stub-host (fn [x] (+ 7 x)))
      (is (= 9 (call-soft f 2)))
      (is (nil? ((host/soft 'hive-knowledge.role.host-seam-test/missing
                            (constantly nil)) :anything)))
      (finally (ns-unmap ns-obj 'stub-host)))))
