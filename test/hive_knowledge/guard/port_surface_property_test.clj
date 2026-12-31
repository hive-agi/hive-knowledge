;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.port-surface-property-test
  "Review N1 of PR #262 as a property: a grant through a consent port implies
   that the registry said human for EXACTLY the identity the grant names. The
   identity grammar is one definition shared by the check and the Evidence
   schema."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-dsl.result :as r]
            [hive-knowledge.guard.consent :as consent]
            [hive-knowledge.host.cloak :as cloak]))

(def ^:private req {:kind :guard-ask :tool "t" :call "c" :rule-id "r" :reason "why"})

(def ^:private gen-via
  "approved-via values: identities, near-identities and junk."
  (gen/one-of [(gen/elements [:dialog :desktop :ntfy :sound :cli :widget :foo :a/dialog])
               (gen/elements ["dialog" "desktop" "true" "sound" "dia\u00A0log" "dia\u200Blog"
                              " dialog" "dialog " "" "\u00A0" "x/y/z" "/dialog" "dialog/"
                              (apply str (repeat 65 "d"))])
               gen/keyword gen/keyword-ns gen/string gen/string-ascii
               (gen/return nil) gen/large-integer gen/boolean]))

(def ^:private gen-registry
  "A registry: identity -> human?, over a pool of identities."
  (gen/map (gen/elements [:dialog :desktop :ntfy :sound :cli :widget :foo :a/dialog])
           gen/boolean))

(def grant-implies-registry-human
  (prop/for-all [via gen-via reg gen-registry]
    (let [asked (atom [])
          surface-of (fn [id] (swap! asked conj id)
                       (if (true? (get reg id)) {:human? true} {:human? false :reason :not-human-surface}))
          asker (cloak/local-asker :notify (fn [_] {:ok :granted :approved-via via}))
          res (consent/ask! asker req #(System/currentTimeMillis) surface-of)]
      (if (r/ok? res)
        (let [id (consent/approved-via (:ok res))]
          (and (consent/surface-id? id)
               (true? (get reg id))
               (= [id] @asked)
               (= id (:consent/surface (:ok res)))
               (consent/valid-evidence? (:ok res))))
        true))))

(deftest a-port-grant-implies-the-registry-said-human-for-that-identity
  (let [res (tc/quick-check 500 grant-implies-registry-human {:seed 1207})]
    (is (:pass? res) (pr-str (select-keys res [:shrunk :fail])))))

(deftest the-identity-grammar
  (testing "identities"
    (doseq [v [:dialog :desktop :a/dialog :x.y_z-1 "dialog" "ns/name" (keyword (apply str (repeat 64 "d")))]]
      (is (some? (consent/surface-identity v)) (pr-str v))))
  (testing "not identities: blank, padded, invisible, non-ASCII, over-long, junk"
    (doseq [v ["" "   " " dialog" "dialog " "\u00A0" "dia\u00A0log" "dia\u200Blog" "diálog"
               "-dialog" ".dialog" "/dialog" "dialog/" (apply str (repeat 65 "d"))
               (keyword (apply str (repeat 65 "d"))) nil true 1 {}]]
      (is (nil? (consent/surface-identity v)) (pr-str v))))
  (testing "the Evidence schema uses the same grammar"
    (let [ev {:consent/channel :notify :consent/surface :dialog :consent/approver "u@dialog"
              :consent/answer :allow :consent/human-surface? true :consent/asked-at 1
              :consent/answered-at 2 :consent/request {}}]
      (is (consent/valid-evidence? ev))
      (is (not (consent/valid-evidence? (assoc ev :consent/surface (keyword "dia\u200Blog")))))
      (is (not (consent/valid-evidence? (assoc ev :consent/approved-via (keyword "\u00A0")))))
      (is (consent/valid-evidence? (assoc ev :consent/approved-via :dialog))))))

(deftest the-default-registry-check
  (testing "hive-notify is not on this classpath: every port grant is refused, naming why"
    (is (= {:human? false :reason :hive-notify-absent} (consent/registry-surface :dialog)))
    (let [asker (cloak/local-asker :notify (fn [_] {:ok :granted :approved-via :dialog}))
          res   (consent/ask! asker req)]
      (is (r/err? res))
      (is (= :no-evidence (:reason res)))
      (is (= :dialog (:surface res)))
      (is (re-find #"hive-notify is not loaded" (:message res))))))
