;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.activation.block-test
  "The FRONTIER block, now owned entirely by this addon.

   The wire shape is asserted HERE because it moved here: the host renders what
   it is handed and no longer knows what a proposal is. `:access` is the one to
   watch, since it is carried internally as the telemetry baseline and must
   never reach the agent."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-knowledge.activation.block :as block]))

(use-fixtures :each (fn [t] (block/reset!) (t) (block/reset!)))

(def ctx {:tool-name "code" :cues #{"carto"} :caller-id "c1"})

;; =============================================================================
;; The wire shape
;; =============================================================================

(deftest a-proposal-carries-four-keys-and-no-more
  (is (= {:id "n1" :title "the neighbour" :T "axiom" :via "refines"}
         (block/wire-proposal {:id "n1" :title "the neighbour"
                               :T :axiom :via :refines}))))

(deftest the-telemetry-baseline-never-reaches-the-agent
  (testing ":access is carried internally to measure conversion, not to be read"
    (is (not (contains? (block/wire-proposal {:id "n1" :title "t" :access 7})
                        :access)))))

(deftest a-row-without-id-and-title-is-dropped
  (testing "a proposal invites the agent to spend a fetch; an id it cannot
            judge spends context to say nothing"
    (is (nil? (block/wire-proposal {:id "n1"})))
    (is (nil? (block/wire-proposal {:title "t"})))
    (is (nil? (block/wire-proposal {:id "" :title "t"})))
    (is (nil? (block/wire-proposal 42)))
    (is (nil? (block/wire-proposal nil)))))

(deftest optional-keys-are-omitted-not-nil
  (let [p (block/wire-proposal {:id "n1" :title "t"})]
    (is (= #{:id :title} (set (keys p))))))

;; =============================================================================
;; The stash handoff
;; =============================================================================

(deftest what-the-provider-stashed-is-what-the-emitter-emits
  (block/put! "c1" [{:id "n1" :title "one" :T :axiom :via :refines :access 3}])
  (is (= [{:id "n1" :title "one" :T "axiom" :via "refines"}] (block/emitter ctx))))

(deftest the-block-is-one-shot
  (testing "a caller with nothing new gets NO block, not the previous one again"
    (block/put! "c1" [{:id "n1" :title "one"}])
    (is (seq (block/emitter ctx)))
    (is (nil? (block/emitter ctx)))))

(deftest an-empty-stash-is-nil-not-an-empty-block
  (is (nil? (block/emitter ctx)))
  (is (nil? (block/emitter {:caller-id nil}))))

(deftest stashes-are-per-caller
  (block/put! "c1" [{:id "n1" :title "one"}])
  (is (nil? (block/emitter {:caller-id "c2"})))
  (is (seq (block/emitter ctx))))

(deftest putting-nothing-stashes-nothing
  (block/put! "c1" [])
  (block/put! "c1" nil)
  (is (nil? (block/emitter ctx))))

(deftest the-proposal-count-is-capped
  (block/put! "c1" (for [i (range (+ 4 block/max-proposals))]
                     {:id (str "n" i) :title (str "title " i)}))
  (is (= block/max-proposals (count (block/emitter ctx)))))

(deftest a-dropped-row-does-not-spend-a-slot
  (block/put! "c1" (concat [{:id "bad"}]
                           (for [i (range block/max-proposals)]
                             {:id (str "n" i) :title (str "t" i)})))
  (is (= block/max-proposals (count (block/emitter ctx))))
  (is (not-any? #(= "bad" (:id %)) (block/emitter {:caller-id "c1"}))))

;; =============================================================================
;; Totality
;; =============================================================================

(deftest a-malformed-stash-costs-the-block-and-nothing-else
  (block/put! "c1" [42 nil {:id "ok" :title "kept"}])
  (is (= [{:id "ok" :title "kept"}] (block/emitter ctx))))
