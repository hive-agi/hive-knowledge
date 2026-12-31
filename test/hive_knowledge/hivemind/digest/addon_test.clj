(ns hive-knowledge.hivemind.digest.addon-test
  "The edge only: which keys are contributed, when, and that they reach the
   running service. Behaviour is covered by service-test and ledger-test."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [hive-addon.protocol :as ap]
            [hive-knowledge.hivemind.digest.addon :as addon]
            [hive-knowledge.hivemind.digest.ledger :as ledger]
            [hive-knowledge.hivemind.digest.ports :as ports]
            [hive-knowledge.hivemind.digest.service :as service]
            [hive-knowledge.host.ext :as ext]
            [hive-knowledge.init :as init]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(use-fixtures :each (fn [f] (addon/uninstall!) (f) (addon/uninstall!)))

(defrecord StaticConfig [cfg]
  ports/IConfigSource
  (current-config [_] cfg))

(defrecord NoSource []
  ports/IDigesterSource
  (digester-for [_ _] nil)
  (available? [_ _] false))

(defn- quiet-service []
  (service/digest-service {:config (->StaticConfig {:enabled? true})
                           :digesters (->NoSource)}))

(deftest hooks-follow-the-enabled-flag
  (is (= {} (addon/hooks {})))
  (is (= {} (addon/hooks {:enabled? false})))
  (is (= #{:hivemind.rows/digest :block/hivemind-digest}
         (set (keys (addon/hooks {:enabled? true}))))))

(deftest the-edge-delegates-to-the-running-service
  (let [svc (quiet-service)
        rows [{:a "l1" :e "started" :m "go" :ts 1}
              {:a "l1" :e "completed" :m "done" :ts 2}]]
    (with-redefs [addon/service (constantly svc)]
      (is (= [{:a "l1" :e "completed" :m "done" :ts 2 :n 2 :since 1}]
             (addon/transform rows {:session-id "c" :project-id "p"})))
      (is (nil? (addon/emitter {:caller-id "c"})))
      (is (nil? (addon/emitter {}))))
    (ports/stop! svc)))

(deftest one-emitted-block-stays-well-under-the-response-budget
  (let [svc (quiet-service)
        w (ledger/->Waiter "coord" "p" 1)
        now (System/currentTimeMillis)]
    (swap! (:ledger svc)
           (fn [l]
             (reduce (fn [l a]
                       (-> (first (ledger/admit l a w now))
                           (ledger/settle a a (apply str (repeat 600 "x")) now)))
                     l ["a" "b" "c" "d"])))
    (with-redefs [addon/service (constantly svc)]
      (let [body (addon/emitter {:caller-id "coord"})]
        (is (seq body))
        (is (<= (count (pr-str body)) addon/max-emit-chars))
        (is (< addon/max-emit-chars 3000) "a fraction of the host's 6000-char response budget")))
    (is (pos? (service/pending-count svc)) "the rest waits for the next call")
    (ports/stop! svc)))

(deftest stop-releases-the-running-service
  (let [svc (addon/service)]
    (is (identical? svc (addon/service)) "one running service")
    (addon/stop!)
    (is (not (ports/open? (:scheduler svc))))
    (is (not (identical? svc (addon/service))) "the next use starts a fresh one")))

(deftest shutdown-resolves-only-loaded-namespaces
  (let [probe 'hive-knowledge.hivemind.digest.unloaded-probe]
    (is (nil? (find-ns probe)))
    (is (nil? (#'init/resolve-loaded (symbol (str probe) "f"))))
    (is (nil? (find-ns probe)) "resolving did not load the namespace")
    (is (= #'addon/uninstall!
           (#'init/resolve-loaded 'hive-knowledge.hivemind.digest.addon/uninstall!)))))

(deftest install-and-uninstall-register-and-deregister-both-keys
  (is (ext/available?) "this suite runs with the host on the classpath")
  (is (= [] (addon/install! {:enabled? false})))
  (is (nil? (ext/get-extension :hivemind.rows/digest)))
  (is (= #{:hivemind.rows/digest :block/hivemind-digest}
         (set (addon/install! {:enabled? true}))))
  (is (some? (ext/get-extension :hivemind.rows/digest)))
  (is (some? (ext/get-extension :block/hivemind-digest)))
  (addon/uninstall!)
  (is (nil? (ext/get-extension :hivemind.rows/digest)))
  (is (nil? (ext/get-extension :block/hivemind-digest))))

(deftest the-addon-record-contributes-the-keys-only-when-enabled
  (let [rec (#'init/make-addon-record)]
    (with-redefs [addon/read-config (constantly {})]
      (is (not (contains? (ap/hooks rec) :hivemind.rows/digest))))
    (with-redefs [addon/read-config (constantly {:enabled? true})]
      (let [hs (ap/hooks rec)]
        (is (contains? hs :hivemind.rows/digest))
        (is (contains? hs :block/hivemind-digest))
        (is (contains? hs :multi/verb) "the existing hooks survive")))))
