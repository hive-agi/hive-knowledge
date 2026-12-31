;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.lifecycle.wrap-var-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.lifecycle.wrap-var :as wrap]))

(defn target
  "Stand-in for a host handler this namespace reaches into."
  [x]
  (str "base:" x))

(def ^:private guard-key ::wrapped?)

(defn- reset-target!
  "Restore an unwrapped, meta-free root."
  []
  (alter-var-root #'target (constantly (fn [x] (str "base:" x)))))

(defn- layer
  "wrapper-fn that composes `tag` around the original."
  [tag]
  (fn [original-fn]
    (fn [x] (str tag "<" (original-fn x) ">"))))

(deftest installs-the-wrapper-and-stashes-the-original
  (reset-target!)
  (is (true? (wrap/wrap-root! #'target guard-key (layer "A"))))
  (is (= "A<base:1>" (target 1)))
  (is (true? (get (meta target) guard-key)))
  (is (fn? (get (meta target) wrap/default-stash-key))))

(deftest rewrap-composes-over-the-original-not-the-previous-wrapper
  (testing "the latch regression: a second call must reach the live var"
    (reset-target!)
    (wrap/wrap-root! #'target guard-key (layer "old"))
    (is (= "old<base:1>" (target 1)))
    (is (true? (wrap/wrap-root! #'target guard-key (layer "new")))
        "a guard key already present must not make the installer skip")
    (is (= "new<base:1>" (target 1))
        "the new wrapper wraps the ORIGINAL — no stacking, no stale closure")))

(deftest rewrap-is-idempotent-in-effect-over-many-calls
  (reset-target!)
  (dotimes [_ 5]
    (wrap/wrap-root! #'target guard-key (layer "A")))
  (is (= "A<base:1>" (target 1))))

(deftest unwrap-restores-the-stashed-original
  (reset-target!)
  (wrap/wrap-root! #'target guard-key (layer "A"))
  (is (true? (wrap/unwrap-root! #'target)))
  (is (= "base:1" (target 1)))
  (is (nil? (wrap/unwrap-root! #'target))
      "nothing stashed on an unwrapped var"))

(deftest a-wrapper-that-ignores-the-original-still-stashes-it
  (testing "constantly-style replacements are recoverable too"
    (reset-target!)
    (wrap/wrap-root! #'target guard-key (constantly (fn [_] "replaced")))
    (is (= "replaced" (target 1)))
    (is (true? (wrap/unwrap-root! #'target)))
    (is (= "base:1" (target 1)))))

(deftest a-caller-supplied-stash-key-is-honoured
  (testing "so a live image wrapped under its own key does not re-latch"
    (reset-target!)
    (let [k ::caller-owned]
      (wrap/wrap-root! #'target guard-key (layer "A") k)
      (is (fn? (get (meta target) k)))
      (is (nil? (get (meta target) wrap/default-stash-key)))
      (wrap/wrap-root! #'target guard-key (layer "B") k)
      (is (= "B<base:1>" (target 1))))))

(deftest a-stash-under-a-different-key-is-not-seen
  (testing "the key is part of the contract; mismatched keys latch by design"
    (reset-target!)
    (wrap/wrap-root! #'target guard-key (layer "A") ::key-one)
    (is (nil? (wrap/wrap-root! #'target guard-key (layer "B") ::key-two)))
    (is (= "A<base:1>" (target 1)))))

(deftest wrap-var!-resolves-a-symbol
  (reset-target!)
  (is (true? (wrap/wrap-var! `target guard-key (layer "A") "test: wrapped")))
  (is (= "A<base:1>" (target 1))))

(deftest wrap-var!-is-nil-for-an-unresolvable-symbol
  (is (nil? (wrap/wrap-var! 'no.such.namespace/missing guard-key (layer "A") "never"))))
