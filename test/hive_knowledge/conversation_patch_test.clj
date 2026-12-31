;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.conversation-patch-test
  "U6.1 — ConvPatch ADT + state apply tests."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-dsl.adt :as adt]
            [hive-dsl.result :as r]
            [hive-knowledge.conversation-patch :as cp]
            [hive-knowledge.conversation-patch.state :as cs]))

;; =============================================================================
;; ADT shape
;; =============================================================================

(deftest adt-shape
  (testing "constructors return ADT values with correct variant"
    (let [add  (cp/add-msg "m1" :user "hello" nil)
          ret  (cp/retract-msg "m1")
          rep  (cp/replace-msg "m1" "world")
          amd  (cp/amend-msg   "m1" {:k :v})
          ann  (cp/annotate    "m1" {:tag :foo})]
      (is (adt/adt? add))
      (is (= :conv-patch/add-msg     (:adt/variant add)))
      (is (= :conv-patch/retract-msg (:adt/variant ret)))
      (is (= :conv-patch/replace-msg (:adt/variant rep)))
      (is (= :conv-patch/amend-msg   (:adt/variant amd)))
      (is (= :conv-patch/annotate    (:adt/variant ann)))))

  (testing "empty-patch is the monoid identity"
    (let [a   (cp/add-msg "m1" :user "x")
          eA  (cp/concat-patch cp/empty-patch a)
          aE  (cp/concat-patch a cp/empty-patch)]
      (is (= a eA))
      (is (= a aE))))

  (testing "concat is associative; nested concats flatten"
    (let [a (cp/add-msg "m1" :user "x")
          b (cp/add-msg "m2" :assistant "y" "m1")
          c (cp/add-msg "m3" :user "z" "m2")
          left  (cp/concat-patch (cp/concat-patch a b) c)
          right (cp/concat-patch a (cp/concat-patch b c))]
      (is (= (cp/flatten-patch left)
             (cp/flatten-patch right)))
      (is (= [a b c] (cp/flatten-patch left))))))

;; =============================================================================
;; touched-msg-ids / op-msg-id
;; =============================================================================

(deftest touched-msg-ids-test
  (let [p (cp/concat-patch
           (cp/add-msg     "m1" :user "x")
           (cp/replace-msg "m2" "y")
           (cp/annotate    "m1" {:k :v})
           cp/empty-patch)]
    (is (= #{"m1" "m2"} (cp/touched-msg-ids p)))))

;; =============================================================================
;; apply-patch — happy path
;; =============================================================================

(deftest apply-add-then-replace
  (let [p (cp/concat-patch
           (cp/add-msg     "m1" :user      "hi")
           (cp/add-msg     "m2" :assistant {:text "hey"} "m1")
           (cp/replace-msg "m2" {:text "hello"}))
        result (cs/apply-patch cs/empty-state p)]
    (is (r/ok? result))
    (let [s (:state (:ok result))]
      (is (= ["m1" "m2"] (:order s)))
      (is (= "m2" (:head s)))
      (is (= {:text "hello"} (get-in s [:msgs "m2" :content])))
      (is (= "m1" (get-in s [:msgs "m2" :parent]))))))

(deftest apply-amend-merges-content-map
  (let [p (cp/concat-patch
           (cp/add-msg   "m1" :assistant {:text "hi" :tone :friendly})
           (cp/amend-msg "m1" {:tone :formal :extra :added}))
        result (cs/apply-patch cs/empty-state p)
        s      (:state (:ok result))]
    (is (r/ok? result))
    (is (= {:text "hi" :tone :formal :extra :added}
           (get-in s [:msgs "m1" :content])))))

(deftest apply-annotate-sidecar
  (let [p (cp/concat-patch
           (cp/add-msg  "m1" :user "x")
           (cp/annotate "m1" {:llm-confidence 0.8})
           (cp/annotate "m1" {:reviewed true}))
        s (:state (:ok (cs/apply-patch cs/empty-state p)))]
    (is (= {:llm-confidence 0.8 :reviewed true}
           (get-in s [:msgs "m1" :annotations])))
    ;; annotate must not touch :content
    (is (= "x" (get-in s [:msgs "m1" :content])))))

(deftest apply-retract-removes-and-updates-head
  (let [p (cp/concat-patch
           (cp/add-msg     "m1" :user "x")
           (cp/add-msg     "m2" :assistant "y" "m1")
           (cp/retract-msg "m2"))
        s (:state (:ok (cs/apply-patch cs/empty-state p)))]
    (is (= ["m1"] (:order s)))
    (is (= "m1" (:head s)))
    (is (not (contains? (:msgs s) "m2")))))

;; =============================================================================
;; apply-patch — error paths
;; =============================================================================

(deftest apply-add-duplicate-msg-id
  (let [p (cp/concat-patch
           (cp/add-msg "m1" :user "x")
           (cp/add-msg "m1" :user "y"))
        result (cs/apply-patch cs/empty-state p)]
    (is (r/err? result))
    (is (= :duplicate-msg-id (:error result)))
    (is (= "m1" (:msg-id result)))
    (is (some? (:state-before result)))))

(deftest apply-retract-unknown
  (let [result (cs/apply-patch cs/empty-state (cp/retract-msg "ghost"))]
    (is (r/err? result))
    (is (= :unknown-msg-id (:error result)))))

(deftest apply-add-unknown-parent
  (let [result (cs/apply-patch cs/empty-state
                               (cp/add-msg "m1" :user "x" "ghost"))]
    (is (r/err? result))
    (is (= :unknown-parent (:error result)))))

(deftest apply-replace-unknown
  (let [result (cs/apply-patch cs/empty-state (cp/replace-msg "ghost" "x"))]
    (is (r/err? result))
    (is (= :unknown-msg-id (:error result)))))

;; =============================================================================
;; Round trip: state → messages-in-order
;; =============================================================================

(deftest messages-in-order-preserves-insertion
  (let [p (cp/concat-patch
           (cp/add-msg "m1" :user      "hello")
           (cp/add-msg "m2" :assistant "hi"    "m1")
           (cp/add-msg "m3" :user      "ok"    "m2"))
        s     (:state (:ok (cs/apply-patch cs/empty-state p)))
        msgs  (cs/messages-in-order s)]
    (is (= ["m1" "m2" "m3"] (mapv :msg-id msgs)))
    (is (= [:user :assistant :user] (mapv :role msgs)))))
