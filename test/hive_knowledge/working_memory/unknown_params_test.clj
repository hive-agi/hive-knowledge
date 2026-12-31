(ns hive-knowledge.working-memory.unknown-params-test
  "A write verb refuses a param it does not take, by name, and writes nothing
   (friction 20261223004717-25e207c5: `content` beside `claim` was dropped and
   the call answered ok)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.working-memory.verbs :as v]
            [hive-spi.working-memory.ports :as ports]
            [hive-spi.working-memory.reference-store :as ref]))

(def ws "20261206145338-62fa303d")

(defn- ctx []
  {:store (ref/make-store)
   :resolve-workspace {ws {:kind :card :title "card"}}
   :caller {:agent "ling-a"}})

(deftest put-refuses-a-param-it-would-drop
  (let [c (ctx)
        r (v/put c {:workspace ws :key "k" :claim "headline" :content "the whole handover"})]
    (is (= :wm/unknown-param (:error r)))
    (is (= ["content"] (:unknown r)))
    (is (str/includes? (:message r) "content"))
    (is (str/includes? (:message r) "claim") "the message names what put takes")
    (is (not (str/includes? (:message r) "whole handover")) "names, never values")
    (is (nil? (ports/get-entry (:store c) ws "k")) "nothing was written")))

(deftest settle-and-abandon-refuse-too
  (let [c   (ctx)
        rev (get-in (v/put c {:workspace ws :key "k" :claim "x"}) [:entry :revision])]
    (is (= ["content"] (:unknown (v/settle c {:workspace ws :key "k" :expected_revision rev :content "t"}))))
    (is (= ["claim"] (:unknown (v/abandon c {:workspace ws :key "k" :expected_revision rev :reason "r" :claim "t"}))))
    (is (= :working (:status (ports/get-entry (:store c) ws "k"))) "the entry is still live")))

(deftest transport-keys-and-nulls-pass
  (is (:ok? (v/put (ctx) {:workspace ws :key "k" :claim "x" :content nil
                          :command "workspace put" :tool "memory" :agent_id "ling-a"
                          :directory "/d" :project_id "p" :async false :timeout_ms 5
                          :_caller_id "ling-a" :_caller_cwd "/d"}))))
