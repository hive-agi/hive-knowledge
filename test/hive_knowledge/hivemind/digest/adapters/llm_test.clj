(ns hive-knowledge.hivemind.digest.adapters.llm-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-knowledge.hivemind.digest.adapters.llm :as model]
            [hive-knowledge.hivemind.digest.ports :as ports]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defrecord FixedClock [t]
  ports/IClock
  (now-ms [_] @t))

(defn- stub-chat [reply seen]
  (fn [backend messages tools]
    (reset! seen {:backend backend :messages messages :tools tools})
    reply))

(deftest llm-digester-calls-chat-and-trims
  (let [seen (atom nil)
        d (model/llm-digester ::backend (stub-chat {:type :text :content " 3 tests pass \n"} seen))]
    (is (= "3 tests pass" (ports/digest-terminal d "l1" ["a" "b"] 40)))
    (is (= ::backend (:backend @seen)))
    (is (nil? (:tools @seen)))
    (let [[sys user] (:messages @seen)]
      (is (str/includes? (:content sys) "at most 40 words"))
      (is (str/includes? (:content sys) "commit sha"))
      (is (str/includes? (:content user) "Agent l1"))
      (is (str/includes? (:content user) "a\n---\nb")))))

(deftest non-text-replies-yield-nil
  (let [seen (atom nil)]
    (doseq [reply [{:type :tool_calls :calls []}
                   {:type :text :content "   "}
                   {:type :text :content nil}
                   {:error :host/absent}
                   nil]]
      (is (nil? (ports/digest-terminal (model/llm-digester ::b (stub-chat reply seen))
                                       "l1" ["x"] 40))
          (pr-str reply)))))

(deftest model-falls-back-to-synthesis-chain
  (is (= "m-explicit" (model/resolve-model {:model "m-explicit"})))
  (is (string? (model/resolve-model {:model nil}))))

(deftest the-source-builds-through-the-factory-and-caches
  (let [calls (atom [])
        backend-for (fn
                      ([m] (swap! calls conj [:default m]) {:backend m})
                      ([bt m] (swap! calls conj [bt m]) {:backend m :type bt}))
        src (model/digester-source (->FixedClock (atom 0)) backend-for)
        d1 (ports/digester-for src {:model "cheap"})
        d2 (ports/digester-for src {:model "cheap"})
        d3 (ports/digester-for src {:model "cheap" :backend :venice})]
    (is (satisfies? ports/ITerminalDigester d1))
    (is (identical? d1 d2) "cached per [model backend]")
    (is (= {:backend "cheap" :type :venice} (:backend d3)))
    (is (= [[:default "cheap"] [:venice "cheap"]] @calls))))

(deftest two-sources-share-no-cache
  (let [n (atom 0)
        backend-for (fn ([m] (swap! n inc) {:backend m}) ([_ m] (swap! n inc) {:backend m}))
        clock (->FixedClock (atom 0))]
    (ports/digester-for (model/digester-source clock backend-for) {:model "m"})
    (ports/digester-for (model/digester-source clock backend-for) {:model "m"})
    (is (= 2 @n))))

(deftest an-unbuildable-backend-is-negatively-cached-for-a-while
  (let [n (atom 0)
        now (atom 1000000)
        backend-for (fn ([_] (swap! n inc) nil) ([_ _] (swap! n inc) nil))
        src (model/digester-source (->FixedClock now) backend-for)]
    (is (ports/available? src {:model "x"}))
    (is (nil? (ports/digester-for src {:model "x"})))
    (is (not (ports/available? src {:model "x"})) "the failure is recorded")
    (is (ports/available? src {:model "other"}) "per [model backend]")
    (is (nil? (ports/digester-for src {:model "x"})))
    (is (= 1 @n) "no rebuild inside the window")
    (swap! now + model/failed-build-ttl-ms 1)
    (is (ports/available? src {:model "x"}) "the window lapses")
    (is (nil? (ports/digester-for src {:model "x"})))
    (is (= 2 @n) "a host that loads later is picked up")
    (let [throwing (model/digester-source (->FixedClock now) (fn [& _] (throw (ex-info "boom" {}))))]
      (is (nil? (ports/digester-for throwing {:model "y"})))
      (is (not (ports/available? throwing {:model "y"})) "a throwing build is recorded too"))))
