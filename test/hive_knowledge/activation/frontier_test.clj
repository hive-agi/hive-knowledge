;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.activation.frontier-test
  "Proposals: the headline-sized offer that makes activation progressive.

   The contract has two halves and they pull against each other. A proposal
   must be CHEAP, or it defeats its own purpose; and it must be JUDGEABLE, or
   the agent cannot decide whether to spend the fetch. The size assertion and
   the drop-the-untitled assertion are those two halves."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.activation.frontier :as frontier]))

(defrecord MapPreview [m]
  frontier/IEntryPreview
  (-preview [_ id] (get m id)))

(defrecord ThrowingPreview []
  frontier/IEntryPreview
  (-preview [_ _] (throw (ex-info "store is down" {}))))

(def previews
  {"n1" {:type "axiom" :title "never nuke data"}
   "n2" {:type "convention" :title "carto is the interface"}
   "n3" {:type "note" :title "a third headline"}
   "n4" {:type "note" :title "a fourth headline"}
   "n5" {:type "note" :title "a fifth headline"}
   "untitled" {:type "note" :title nil}})

(defn ring-of [& ids] (mapv (fn [id] {:id id :score 1.0 :via :refines}) ids))

;; =============================================================================
;; title-of — pure
;; =============================================================================

(deftest title-is-the-first-real-line
  (is (= "AXIOM: x" (frontier/title-of "# AXIOM: x\n\nbody paragraph")))
  (is (= "second" (frontier/title-of "\n\n   \nsecond\nthird")))
  (testing "nothing usable is nil, never a blank string that would render as a
            proposal the agent cannot judge"
    (is (nil? (frontier/title-of "\n\n   \n")))
    (is (nil? (frontier/title-of "")))
    (is (nil? (frontier/title-of nil)))))

(deftest a-long-title-is-trimmed-and-marked
  (let [t (frontier/title-of (apply str (repeat 500 "z")))]
    (is (= (+ frontier/max-title-chars 3) (count t)))
    (is (str/ends-with? t "..."))))

;; =============================================================================
;; The two halves of the contract
;; =============================================================================

(deftest a-proposal-stays-headline-sized
  (testing "the whole point: four proposals cost less than one axiom body"
    (binding [frontier/*entry-preview* (->MapPreview previews)]
      (let [rendered (pr-str (frontier/propose (apply ring-of (keys previews)) {}))]
        (is (< (count rendered) 600)
            "four proposals in under 600 chars, against 2000-5000 for one body")))))

(deftest an-unjudgeable-proposal-is-dropped
  (testing "an id with no title is digits the agent has no basis to choose, so
            offering it spends context to say nothing"
    (binding [frontier/*entry-preview* (->MapPreview previews)]
      (is (= ["n1"] (mapv :id (frontier/propose (ring-of "untitled" "n1") {}))))))
  (testing "an id the store does not know at all is dropped the same way"
    (binding [frontier/*entry-preview* (->MapPreview previews)]
      (is (= ["n1"] (mapv :id (frontier/propose (ring-of "no-such-id" "n1") {})))))))

(deftest a-proposal-carries-what-it-needs-and-no-more
  (binding [frontier/*entry-preview* (->MapPreview previews)]
    (let [p (first (frontier/propose (ring-of "n1") {}))]
      (is (= {:id "n1" :title "never nuke data" :T "axiom" :via :refines} p))
      (is (= #{:id :title :T :via} (set (keys p)))
          "no score, no body, no tags: nothing the agent cannot act on"))))

;; =============================================================================
;; Damping — an id is offered once
;; =============================================================================

(deftest what-is-already-pinned-is-not-also-proposed
  (testing "proposing an entry that rides the same response in full is waste"
    (binding [frontier/*entry-preview* (->MapPreview previews)]
      (is (= ["n2"] (mapv :id (frontier/propose (ring-of "n1" "n2") {:pinned #{"n1"}})))))))

(deftest a-declined-offer-is-not-repeated
  (testing "re-offering what the agent skipped is how a sidebar becomes noise"
    (binding [frontier/*entry-preview* (->MapPreview previews)]
      (is (= ["n2"] (mapv :id (frontier/propose (ring-of "n1" "n2") {:offered #{"n1"}})))))))

(deftest ranking-survives-the-subtraction
  (testing "unseen filters, it does not reorder"
    (binding [frontier/*entry-preview* (->MapPreview previews)]
      (is (= ["n1" "n3"]
             (mapv :id (frontier/propose (ring-of "n1" "n2" "n3") {:offered #{"n2"}})))))))

(deftest the-cap-holds
  (binding [frontier/*entry-preview* (->MapPreview previews)]
    (is (= frontier/max-proposals
           (count (frontier/propose (apply ring-of (keys previews)) {}))))
    (is (= 1 (count (frontier/propose (apply ring-of (keys previews)) {} 1))))))

(deftest a-slot-is-not-spent-on-an-unpreviewable-id
  (testing "the cap counts what is OFFERED, so a dropped row does not silently
            cost the caller one of its four"
    (binding [frontier/*entry-preview* (->MapPreview previews)]
      (is (= ["n1" "n2" "n3" "n4"]
             (mapv :id (frontier/propose
                        (ring-of "untitled" "n1" "no-such" "n2" "n3" "n4" "n5") {})))))))

;; =============================================================================
;; Totality
;; =============================================================================

(deftest an-unreachable-store-costs-the-proposals-and-nothing-else
  (binding [frontier/*entry-preview* (->ThrowingPreview)]
    (is (thrown? Exception (frontier/-preview frontier/*entry-preview* "n1"))
        "the stub really does throw, so the next assertion is not vacuous")
    (is (= [] (try (frontier/propose (ring-of "n1") {})
                   (catch Throwable _ ::threw))))))

(deftest an-empty-ring-is-empty-not-nil
  (binding [frontier/*entry-preview* (->MapPreview previews)]
    (is (= [] (frontier/propose [] {})))
    (is (= [] (frontier/propose [] {:pinned #{"n1"} :offered #{"n2"}})))))
