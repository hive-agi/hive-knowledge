;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.conversation-patch.replay-test
  "U6.1 — replay / squash / rebase / append-turn semantics."
  (:require [clojure.test :refer [deftest is]]
            [hive-dsl.result :as r]
            [hive-knowledge.conversation-patch :as cp]
            [hive-knowledge.conversation-patch.replay :as rep]
            [hive-knowledge.conversation-patch.state :as cs]
            [hive-schemas.test :as hst]
            [hive-knowledge.conversation-patch.test-gen :as tg]))

;; =============================================================================
;; Test fixtures
;; =============================================================================

(defn- mk-turn [turn-id patch & [parent provenance]]
  (rep/make-turn {:turn-id        turn-id
                  :patch          patch
                  :parent-turn-id parent
                  :provenance     (or provenance {})}))

(defn- sample-conversation
  "Three-turn conversation: user → assistant → user follow-up."
  []
  [(mk-turn "t1" (cp/add-msg "m1" :user      "what is 2+2?"))
   (mk-turn "t2" (cp/add-msg "m2" :assistant {:text "5"} "m1") "t1")
   (mk-turn "t3" (cp/add-msg "m3" :user      "are you sure?" "m2") "t2")])

;; =============================================================================
;; replay
;; =============================================================================

(deftest replay-empty-conversation
  (let [result (rep/replay [])]
    (is (r/ok? result))
    (is (= cs/empty-state (:state (:ok result))))))

(deftest replay-folds-patches-in-order
  (let [turns  (sample-conversation)
        result (rep/replay turns)]
    (is (r/ok? result))
    (let [s (:state (:ok result))]
      (is (= ["m1" "m2" "m3"] (:order s)))
      (is (= "m3" (:head s)))
      (is (= 3 (count (:msgs s)))))))

(deftest replay-surfaces-error-with-turn-id
  (let [turns  [(mk-turn "t1" (cp/add-msg "m1" :user "x"))
                ;; t2 references a parent that doesn't exist yet
                (mk-turn "t2" (cp/add-msg "m2" :user "y" "ghost"))]
        result (rep/replay turns)]
    (is (r/err? result))
    (is (= :unknown-parent (:error result)))
    (is (= "t2" (:turn-id result)))))

;; =============================================================================
;; squash — produces composite patch + final state
;; =============================================================================

(deftest squash-yields-composite-patch
  (let [turns  (sample-conversation)
        result (rep/squash turns)]
    (is (r/ok? result))
    (is (= 3 (:turn-count (:ok result))))
    ;; the composite patch contains every atomic op
    (let [composite (:patch (:ok result))]
      (is (= 3 (count (cp/flatten-patch composite)))))))

(deftest squash-state-equals-replay-state
  (let [turns       (sample-conversation)
        replay-res  (rep/replay turns)
        squash-res  (rep/squash turns)]
    (is (= (:state (:ok replay-res))
           (:state (:ok squash-res))))))

;; =============================================================================
;; rebase
;; =============================================================================

(deftest rebase-substitutes-and-replays
  ;; Original: t2 says "5" (wrong). Rebase t2 to say "4". t3 still
  ;; references m2 (the assistant message) by its id, so it survives.
  (let [turns     (sample-conversation)
        corrected (cp/add-msg "m2" :assistant {:text "4"} "m1")
        result    (rep/rebase turns "t2" corrected)]
    (is (r/ok? result))
    (let [{:keys [turns state]} (:ok result)]
      (is (= 3 (count turns)))
      (is (= "t2"          (:turn/id (nth turns 1))))
      (is (= corrected     (:turn/patch (nth turns 1))))
      (is (= ["m1" "m2" "m3"] (:order state)))
      (is (= {:text "4"} (get-in state [:msgs "m2" :content]))))))

(deftest rebase-unknown-turn-id
  (let [turns  (sample-conversation)
        result (rep/rebase turns "ghost" cp/empty-patch)]
    (is (r/err? result))
    (is (= :unknown-turn-id (:error result)))))

(deftest rebase-incompatible-correction-surfaces-error
  ;; If we rebase t1 to add a different msg-id, t2's :parent "m1"
  ;; reference goes dangling and rebase fails with :unknown-parent.
  (let [turns       (sample-conversation)
        replacement (cp/add-msg "m1-prime" :user "different question")
        result      (rep/rebase turns "t1" replacement)]
    (is (r/err? result))
    (is (= :unknown-parent (:error result)))))

;; =============================================================================
;; append-turn
;; =============================================================================

(deftest append-turn-success-extends-conversation
  (let [turns  (sample-conversation)
        new-t  (mk-turn "t4" (cp/add-msg "m4" :assistant {:text "yes"} "m3"))
        result (rep/append-turn turns new-t)]
    (is (r/ok? result))
    (is (= 4 (count (:turns (:ok result)))))
    (is (= "m4" (:head (:state (:ok result)))))))

(deftest append-turn-failure-reports-turn-id
  (let [turns  (sample-conversation)
        bad-t  (mk-turn "t-bad" (cp/replace-msg "ghost" "x"))
        result (rep/append-turn turns bad-t)]
    (is (r/err? result))
    (is (= :unknown-msg-id (:error result)))
    (is (= "t-bad" (:turn-id result)))))

;; =============================================================================
;; turn?
;; =============================================================================

(deftest turn-predicate
  (is (rep/turn? (mk-turn "t1" cp/empty-patch)))
  (is (not (rep/turn? {})))
  (is (not (rep/turn? nil))))

;; =============================================================================
;; Schema-driven facets (inputs: tg/SmallTurns, ids t0..t3 over msg-ids m1..m3)
;; =============================================================================

(defn- fold-turns
  "Oracle: fold apply-patch over the turns, tagging the first error."
  [turns]
  (reduce (fn [s t]
            (let [r (cs/apply-patch s (:turn/patch t))]
              (if (:ok r)
                (:state (:ok r))
                (reduced {::err (:error r) :turn-id (:turn/id t) :state-before s}))))
          cs/empty-state
          turns))

(hst/deftrifecta-from-schema replay-law
  hive-knowledge.conversation-patch.replay/replay
  {:in          [:cat tg/SmallTurns]
   :out         rep/ReplayResult
   :rel         (fn [[turns] out]
                  (let [expected (fold-turns turns)]
                    (if (::err expected)
                      (and (= (::err expected) (:error out))
                           (= (:turn-id expected) (:turn-id out))
                           (= (:state-before expected) (:state-before out)))
                      (and (= expected (:state (:ok out)))
                           (= turns (:turns (:ok out)))))))
   :num-tests   200})

(hst/deftrifecta-from-schema squash-law
  hive-knowledge.conversation-patch.replay/squash
  {:in          tg/SmallTurns
   :out         rep/SquashResult
   :rel         (fn [turns out]
                  (if (r/err? (rep/replay turns))
                    (= (rep/replay turns) out)
                    (and (= (:state (:ok (rep/replay turns))) (:state (:ok out)))
                         (= (count turns) (:turn-count (:ok out)))
                         (= (mapcat (comp cp/flatten-patch :turn/patch) turns)
                            (cp/flatten-patch (:patch (:ok out)))))))
   :num-tests   200})

(hst/deftrifecta-from-schema rebase-law
  hive-knowledge.conversation-patch.replay/rebase
  {:in          [:cat tg/SmallTurns tg/TurnId tg/SmallOp]
   :out         rep/RebaseResult
   :rel         (fn [[turns at fix] out]
                  (if-not (some #(= at (:turn/id %)) turns)
                    (= {:error :unknown-turn-id :turn-id at} out)
                    (let [turns' (mapv #(if (= at (:turn/id %)) (assoc % :turn/patch fix) %) turns)
                          rr     (rep/replay turns')]
                      (if (r/err? rr)
                        (= rr out)
                        (and (= turns' (:turns (:ok out)))
                             (= (:state (:ok rr)) (:state (:ok out))))))))
   :num-tests   200})

(hst/deftrifecta-from-schema append-turn-law
  hive-knowledge.conversation-patch.replay/append-turn
  {:in          [:cat tg/SmallTurns [:and {:gen/schema tg/SmallOp
                                           :gen/fmap #(rep/make-turn {:turn-id "tx" :patch %})}
                                     rep/Turn]]
   :out         rep/AppendResult
   ;; appending succeeds exactly when the extended history replays, and then
   ;; agrees with that replay; a broken base or bad turn surfaces its error.
   :rel         (fn [[turns t] out]
                  (let [replayed (rep/replay (conj turns t))]
                    (if (r/ok? replayed)
                      (and (= (conj turns t) (:turns (:ok out)))
                           (= (:state (:ok replayed)) (:state (:ok out))))
                      (and (r/err? out)
                           (= (:error replayed) (:error out))
                           (= (:turn-id replayed) (:turn-id out))))))
   :num-tests   200})
