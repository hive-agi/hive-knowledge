;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.conversation-patch.algebra-test
  "U6.1 — algebra layer (canonicalize, simplify, commute?, conflicts,
   merge-patches, subsumes?, invert-syntactic).

   Mirrors the deftrifecta shape used by `carto-editing.patch-algebra`
   tests but adapted to the conversation domain."
  (:require [clojure.test :refer [deftest is]]
            [hive-dsl.result :as r]
            [hive-knowledge.conversation-patch :as cp]
            [hive-knowledge.conversation-patch.algebra :as alg]
            [hive-schemas.test :as hst]
            [hive-knowledge.conversation-patch.test-gen :as tg]))

;; =============================================================================
;; op-anchor
;; =============================================================================

(deftest op-anchor-shape
  (is (= {:variant :add-msg     :msg-id "m1"}
         (alg/op-anchor (cp/add-msg "m1" :user "x"))))
  (is (= {:variant :retract-msg :msg-id "m1"}
         (alg/op-anchor (cp/retract-msg "m1"))))
  (is (= {:variant :replace-msg :msg-id "m1"}
         (alg/op-anchor (cp/replace-msg "m1" "y"))))
  (is (nil? (alg/op-anchor cp/empty-patch)))
  (is (nil? (alg/op-anchor (cp/concat-patch
                            (cp/add-msg "m1" :user "x")
                            (cp/add-msg "m2" :user "y"))))))

;; =============================================================================
;; simplify
;; =============================================================================

(deftest simplify-drops-add-retract-pair
  (let [p (cp/concat-patch
           (cp/add-msg     "m1" :user "x")
           (cp/retract-msg "m1"))
        simp (alg/simplify p)]
    (is (= [] (cp/flatten-patch simp)))))

(deftest simplify-drops-retract-add-pair-too
  (let [p (cp/concat-patch
           (cp/retract-msg "m1")
           (cp/add-msg     "m1" :user "x"))
        simp (alg/simplify p)]
    (is (= [] (cp/flatten-patch simp)))))

(deftest simplify-keeps-only-last-replace-per-id
  (let [p (cp/concat-patch
           (cp/replace-msg "m1" "v1")
           (cp/replace-msg "m1" "v2")
           (cp/replace-msg "m1" "v3")
           (cp/replace-msg "m2" "k1"))
        simp  (alg/simplify p)
        flat  (cp/flatten-patch simp)]
    (is (= 2 (count flat)))
    (is (some #(= "v3" (:new-content %)) flat))
    (is (some #(= "k1" (:new-content %)) flat))
    (is (not-any? #(= "v1" (:new-content %)) flat))
    (is (not-any? #(= "v2" (:new-content %)) flat))))

;; =============================================================================
;; canonicalize / equiv?
;; =============================================================================

(deftest canonicalize-is-idempotent
  (let [p (cp/concat-patch
           (cp/add-msg "m2" :user "y")
           (cp/add-msg "m1" :user "x")
           (cp/replace-msg "m1" "v1")
           (cp/replace-msg "m1" "v2"))
        c1 (alg/canonicalize p)
        c2 (alg/canonicalize c1)]
    (is (= (cp/flatten-patch c1) (cp/flatten-patch c2)))))

(deftest equiv-ignores-order-on-disjoint-targets
  (let [a (cp/concat-patch
           (cp/add-msg "m1" :user "x")
           (cp/add-msg "m2" :user "y"))
        b (cp/concat-patch
           (cp/add-msg "m2" :user "y")
           (cp/add-msg "m1" :user "x"))]
    (is (alg/equiv? a b))))

;; =============================================================================
;; commute?
;; =============================================================================

(deftest commute-true-on-disjoint-msg-ids
  (is (alg/commute? (cp/add-msg "m1" :user "x")
                    (cp/add-msg "m2" :user "y"))))

(deftest commute-false-on-shared-msg-id
  (is (not (alg/commute? (cp/replace-msg "m1" "v1")
                         (cp/replace-msg "m1" "v2")))))

;; =============================================================================
;; conflicts / merge-patches
;; =============================================================================

(deftest conflict-replace-replace
  (let [a (cp/replace-msg "m1" "v1")
        b (cp/replace-msg "m1" "v2")
        cs (alg/conflicts a b)]
    (is (= 1 (count cs)))
    (is (= :replace-replace (:type (first cs))))
    (is (= {:msg-id "m1"} (:anchor (first cs))))))

(deftest conflict-retract-then-mutate
  (let [a (cp/retract-msg "m1")
        b (cp/replace-msg "m1" "v")]
    (is (some #(= :retract-then-mutate (:type %)) (alg/conflicts a b)))))

(deftest conflict-add-add-collision
  (let [a (cp/add-msg "m1" :user "x")
        b (cp/add-msg "m1" :user "y")]
    (is (some #(= :add-add-collision (:type %)) (alg/conflicts a b)))))

(deftest no-conflict-on-disjoint-ids
  (let [a (cp/add-msg     "m1" :user "x")
        b (cp/replace-msg "m2" "y")]
    (is (empty? (alg/conflicts a b)))))

(deftest merge-patches-success
  (let [a (cp/add-msg "m1" :user      "x")
        b (cp/add-msg "m2" :assistant "y" "m1")
        result (alg/merge-patches a b)]
    (is (r/ok? result))
    (is (= 2 (count (cp/flatten-patch (:patch (:ok result))))))))

(deftest merge-patches-conflict
  (let [a (cp/replace-msg "m1" "v1")
        b (cp/replace-msg "m1" "v2")
        result (alg/merge-patches a b)]
    (is (r/err? result))
    (is (= :conflict (:error result)))
    (is (seq (:conflicts result)))))

;; =============================================================================
;; project-by-msg / group-by-msg
;; =============================================================================

(deftest project-by-msg-keeps-only-listed-ids
  (let [p (cp/concat-patch
           (cp/add-msg     "m1" :user "x")
           (cp/replace-msg "m2" "y")
           (cp/annotate    "m3" {:k :v}))
        kept (alg/project-by-msg p #{"m1" "m3"})]
    (is (= #{"m1" "m3"} (cp/touched-msg-ids kept)))))

(deftest group-by-msg-buckets-correctly
  (let [p (cp/concat-patch
           (cp/add-msg  "m1" :user "x")
           (cp/annotate "m1" {:k :v})
           (cp/replace-msg "m2" "y"))
        grouped (alg/group-by-msg p)]
    (is (contains? grouped "m1"))
    (is (contains? grouped "m2"))
    (is (= 2 (count (cp/flatten-patch (get grouped "m1")))))
    (is (= 1 (count (cp/flatten-patch (get grouped "m2")))))))

;; =============================================================================
;; subsumes?
;; =============================================================================

(deftest subsumes-superset
  (let [big   (cp/concat-patch
               (cp/add-msg "m1" :user "x")
               (cp/add-msg "m2" :user "y"))
        small (cp/add-msg "m1" :user "x")]
    (is (alg/subsumes? big small))
    (is (not (alg/subsumes? small big)))))

;; =============================================================================
;; invert-syntactic
;; =============================================================================

(deftest invert-add-msg-yields-retract
  (let [p (cp/add-msg "m1" :user "x")
        result (alg/invert-syntactic p)]
    (is (r/ok? result))
    (is (= :conv-patch/retract-msg
           (:adt/variant (:patch (:ok result)))))))

(deftest invert-empty-yields-empty
  (let [result (alg/invert-syntactic cp/empty-patch)]
    (is (r/ok? result))
    (is (= :conv-patch/empty (:adt/variant (:patch (:ok result)))))))

(deftest invert-concat-reverses-children
  (let [a (cp/add-msg "m1" :user "x")
        b (cp/add-msg "m2" :user "y" "m1")
        p (cp/concat-patch a b)
        result (alg/invert-syntactic p)
        flat   (cp/flatten-patch (:patch (:ok result)))]
    (is (r/ok? result))
    ;; reverse order: invert(b) before invert(a)
    (is (= ["m2" "m1"] (mapv :msg-id flat)))
    (is (every? #(= :conv-patch/retract-msg (:adt/variant %)) flat))))

(deftest invert-replace-needs-old-state
  (let [result (alg/invert-syntactic (cp/replace-msg "m1" "v"))]
    (is (r/err? result))
    (is (= :needs-old-state (:error result)))))

(deftest invert-retract-needs-old-state
  (let [result (alg/invert-syntactic (cp/retract-msg "m1"))]
    (is (r/err? result))
    (is (= :needs-old-state (:error result)))))

;; =============================================================================
;; Schema-driven facets (inputs: tg/SmallPatch, a subtype of cp/Patch whose
;; msg-ids collide, so cancellation and conflict branches are reached)
;; =============================================================================

(defn- variants [p] (mapv :adt/variant (cp/flatten-patch p)))

(hst/deftrifecta-from-schema op-anchor-law
  hive-knowledge.conversation-patch.algebra/op-anchor
  {:in          tg/SmallOp
   :out         [:maybe alg/Anchor]
   :rel         (fn [p out]
                  (and (= (:msg-id out) (cp/op-msg-id p))
                       (= (nil? out) (contains? #{:conv-patch/concat :conv-patch/empty}
                                                (:adt/variant p)))))
   :golden-path "test/golden/conversation_patch/op-anchor.edn"
   :num-tests   150})

(hst/deftrifecta-from-schema simplify-law
  hive-knowledge.conversation-patch.algebra/simplify
  {:in          tg/SmallPatch
   :out         cp/Patch
   ;; kept ops are a subset of the input; at most one replace per msg-id
   ;; survives; amend/annotate always pass through.
   :rel         (fn [p out]
                  (let [in-ops  (cp/flatten-patch p)
                        out-ops (cp/flatten-patch out)
                        pass    #{:conv-patch/amend-msg :conv-patch/annotate}]
                    (and (every? (set in-ops) out-ops)
                         (every? #(<= % 1)
                                 (vals (frequencies
                                        (keep #(when (= :conv-patch/replace-msg (:adt/variant %))
                                                 (:msg-id %))
                                              out-ops))))
                         (= (filter (comp pass :adt/variant) in-ops)
                            (filter (comp pass :adt/variant) out-ops)))))
   :num-tests   200})

(hst/deftrifecta-from-schema canonicalize-law
  hive-knowledge.conversation-patch.algebra/canonicalize
  {:in          tg/SmallPatch
   :out         cp/Patch
   :rel         (fn [p out]
                  (and (= (cp/flatten-patch out)
                          (cp/flatten-patch (alg/canonicalize out)))
                       (every? (set (cp/flatten-patch p)) (cp/flatten-patch out))))
   :num-tests   200})

(hst/deftrifecta-from-schema commute-law
  hive-knowledge.conversation-patch.algebra/commute?
  {:in          [:cat tg/SmallPatch tg/SmallPatch]
   :out         :boolean
   :rel         (fn [[a b] out]
                  (and (= out (alg/commute? b a))
                       (= out (not-any? (cp/touched-msg-ids a) (cp/touched-msg-ids b)))))
   :num-tests   200})

(hst/deftrifecta-from-schema equiv-law
  hive-knowledge.conversation-patch.algebra/equiv?
  {:in          [:cat tg/SmallPatch tg/SmallPatch]
   :out         :boolean
   :rel         (fn [[a b] out]
                  (and (= out (alg/equiv? b a))
                       (alg/equiv? a a)
                       (alg/equiv? a (alg/canonicalize a))))
   :num-tests   200})

(hst/deftrifecta-from-schema conflicts-law
  hive-knowledge.conversation-patch.algebra/conflicts
  {:in          [:cat tg/SmallPatch tg/SmallPatch]
   :out         [:vector alg/Conflict]
   :rel         (fn [[a b] out]
                  (every? (fn [{:keys [a-op b-op anchor]}]
                            (and (some #{a-op} (cp/flatten-patch a))
                                 (some #{b-op} (cp/flatten-patch b))
                                 (= (:msg-id anchor) (:msg-id a-op) (:msg-id b-op))))
                          out))
   :num-tests   200})

(hst/deftrifecta-from-schema merge-patches-law
  hive-knowledge.conversation-patch.algebra/merge-patches
  {:in          [:cat tg/SmallPatch tg/SmallPatch]
   :out         alg/MergeResult
   :rel         (fn [[a b] out]
                  (if (empty? (alg/conflicts a b))
                    (alg/equiv? (:patch (:ok out)) (cp/concat-patch a b))
                    (and (= :conflict (:error out))
                         (= (:conflicts out) (alg/conflicts a b)))))
   :num-tests   200})

(hst/deftrifecta-from-schema project-by-msg-law
  hive-knowledge.conversation-patch.algebra/project-by-msg
  {:in          [:cat tg/SmallPatch [:set tg/SmallId]]
   :out         cp/Patch
   :rel         (fn [[p ids] out]
                  (= (cp/flatten-patch out)
                     (filter (comp (set ids) :msg-id) (cp/flatten-patch p))))
   :num-tests   200})

(hst/deftrifecta-from-schema group-by-msg-law
  hive-knowledge.conversation-patch.algebra/group-by-msg
  {:in          tg/SmallPatch
   :out         [:map-of :any cp/Patch]
   :rel         (fn [p out]
                  (and (= (set (keys out)) (cp/touched-msg-ids p))
                       (every? (fn [[k bucket]] (= #{k} (cp/touched-msg-ids bucket))) out)
                       (= (count (cp/flatten-patch p))
                          (reduce + (map (comp count cp/flatten-patch) (vals out))))))
   :num-tests   200})

(hst/deftrifecta-from-schema subsumes-law
  hive-knowledge.conversation-patch.algebra/subsumes?
  {:in          [:cat tg/SmallPatch tg/SmallPatch]
   :out         :boolean
   :rel         (fn [[a b] out]
                  (and (alg/subsumes? a a)
                       (alg/subsumes? a cp/empty-patch)
                       (or (not out)
                           (every? (set (cp/flatten-patch (alg/canonicalize a)))
                                   (cp/flatten-patch (alg/canonicalize b))))))
   :num-tests   200})

(hst/deftrifecta-from-schema invert-syntactic-law
  hive-knowledge.conversation-patch.algebra/invert-syntactic
  {:in          tg/SmallPatch
   :out         alg/InvertResult
   ;; ok exactly when every op is an add-msg; the inverse retracts the same
   ;; ids in reverse order. Otherwise the non-add ops are reported.
   :rel         (fn [p out]
                  (let [ops (cp/flatten-patch p)
                        adds? #(= :conv-patch/add-msg (:adt/variant %))]
                    (if (every? adds? ops)
                      (and (every? #{:conv-patch/retract-msg} (variants (:patch (:ok out))))
                           (= (reverse (map :msg-id ops))
                              (map :msg-id (cp/flatten-patch (:patch (:ok out))))))
                      (and (= :needs-old-state (:error out))
                           (= (:ops out) (remove adds? ops))))))
   :num-tests   200})
