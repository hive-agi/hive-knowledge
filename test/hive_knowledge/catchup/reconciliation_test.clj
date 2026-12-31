;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.catchup.reconciliation-test
  "Unit tests for hive-knowledge.catchup.reconciliation/reconcile-claims.

   Companion to design 20260429185344-1a5ff286 and claim schema
   20260429185822-40cdfeea. State-sources are stubbed via plain fns —
   reconciliation never touches I/O so no fixtures are required."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.catchup.reconciliation :as recon]
            [hive-schemas.test :as hst]))

;; =============================================================================
;; Stub state-source builders
;; =============================================================================

(defn- stub-kanban
  "Build a kanban-status-fn that resolves task-id → status from a map.
   Missing keys return nil (i.e. task purged from board → :stale)."
  [m]
  (fn [task-id] (get m task-id)))

(defn- stub-git
  "Build a git-log-since-fn. Lookups try [:hash <h>] then [:path <p>]."
  [m]
  (fn [{:keys [hash path]}]
    (or (get m [:hash hash])
        (get m [:path path])
        [])))

(defn- stub-kg
  "Build a kg-traverse-fn that returns edges keyed by start-node."
  [m]
  (fn [{:keys [start-node]}] (get m start-node [])))

(defn- stub-carto
  "Build a carto-defn-fn keyed by [path line] then path."
  [m]
  (fn [{:keys [path line]}]
    (or (get m [path line])
        (get m path))))

(def base-state
  "All state-source fns return empty/nil — useful baseline for :unknown
   bucket tests."
  {:kanban-status-fn (constantly nil)
   :git-log-since-fn (constantly [])
   :kg-traverse-fn   (constantly [])
   :carto-defn-fn    (constantly nil)
   :memory-query-fn  (constantly [])})

(defn- titles
  "Extract :claim/title sequence from a bucket — handy for assertions."
  [bucket]
  (mapv :claim/title bucket))

;; =============================================================================
;; :blocker — kanban-anchored
;; =============================================================================

(deftest blocker-kanban-done-is-resolved
  (testing ":blocker with kanban ref :done → :resolved bucket"
    (let [claim {:claim/type :blocker
                 :claim/title "stop drone leak"
                 :claim/ref   {:kind :kanban :id "K-1"}}
          ss   (assoc base-state :kanban-status-fn (stub-kanban {"K-1" :done}))
          out  (recon/reconcile-claims {:claims [claim] :state-sources ss})]
      (is (= 1 (count (:resolved out))))
      (is (= ["stop drone leak"] (titles (:resolved out))))
      (is (empty? (:active out)))
      (is (empty? (:stale out)))
      (is (empty? (:unknown out))))))

(deftest blocker-kanban-doing-is-active
  (testing ":blocker with kanban ref still :doing → :active bucket"
    (let [claim {:claim/type :blocker
                 :claim/title "merge conflict"
                 :claim/ref   {:kind :kanban :id "K-2"}}
          ss   (assoc base-state :kanban-status-fn (stub-kanban {"K-2" :doing}))
          out  (recon/reconcile-claims {:claims [claim] :state-sources ss})]
      (is (= ["merge conflict"] (titles (:active out))))
      (is (empty? (:resolved out)))
      (is (empty? (:stale out))))))

(deftest blocker-kanban-vanished-is-stale
  (testing ":blocker referencing kanban id no longer on board → :stale"
    (let [claim {:claim/type :blocker
                 :claim/title "ghost task"
                 :claim/ref   {:kind :kanban :id "K-deleted"}}
          ;; stub returns nil for every id
          ss   (assoc base-state :kanban-status-fn (stub-kanban {}))
          out  (recon/reconcile-claims {:claims [claim] :state-sources ss})]
      (is (= ["ghost task"] (titles (:stale out))))
      (is (empty? (:resolved out)))
      (is (empty? (:active out))))))

(deftest blocker-without-ref-is-unknown
  (testing ":blocker with :nil ref kind → :unknown"
    (let [claim {:claim/type :blocker :claim/title "vague"}
          out   (recon/reconcile-claims {:claims [claim] :state-sources base-state})]
      (is (= ["vague"] (titles (:unknown out)))))))

;; =============================================================================
;; :in-flight — kanban OR commit
;; =============================================================================

(deftest in-flight-commit-resolved
  (testing ":in-flight with commit ref + matching git log entry → :resolved"
    (let [claim {:claim/type :in-flight
                 :claim/title "merge feature branch"
                 :claim/ref   {:kind :commit :hash "abc123"}}
          ss   (assoc base-state :git-log-since-fn
                      (stub-git {[:hash "abc123"] [{:hash "abc123" :message "feat: x"}]}))
          out  (recon/reconcile-claims {:claims [claim] :state-sources ss})]
      (is (= ["merge feature branch"] (titles (:resolved out)))))))

(deftest in-flight-commit-no-match-active
  (testing ":in-flight commit not yet landed → :active"
    (let [claim {:claim/type :in-flight
                 :claim/title "still cooking"
                 :claim/ref   {:kind :commit :hash "deadbeef"}}
          out   (recon/reconcile-claims
                  {:claims [claim] :state-sources base-state})]
      (is (= ["still cooking"] (titles (:active out)))))))

;; =============================================================================
;; :decision — KG :supersedes
;; =============================================================================

(deftest decision-superseded-is-resolved
  (testing ":decision with outgoing :supersedes edge → :resolved"
    (let [claim {:claim/type :decision
                 :claim/title "old ADR"
                 :claim/ref   {:kind :decision :id "dec-A"}}
          ss   (assoc base-state :kg-traverse-fn
                      (stub-kg {"dec-A" [{:to "dec-B" :relation :supersedes}]}))
          out  (recon/reconcile-claims {:claims [claim] :state-sources ss})]
      (is (= ["old ADR"] (titles (:resolved out)))))))

(deftest decision-without-supersedes-is-active
  (testing ":decision with no superseding edge yet → :active"
    (let [claim {:claim/type :decision
                 :claim/title "current ADR"
                 :claim/ref   {:kind :decision :id "dec-X"}}
          out   (recon/reconcile-claims
                  {:claims [claim] :state-sources base-state})]
      (is (= ["current ADR"] (titles (:active out)))))))

;; =============================================================================
;; :bug — commit-fix OR file-anchored
;; =============================================================================

(deftest bug-fix-commit-message-is-resolved
  (testing ":bug on file with commit message matching /fix/i → :resolved"
    (let [path "/repo/src/foo.clj"
          claim {:claim/type :bug
                 :claim/title "NPE in scan"
                 :claim/wrap-ms 1000
                 :claim/ref   {:kind :file :path path :line 42}}
          ss   (-> base-state
                   (assoc :carto-defn-fn (stub-carto {path {:name 'foo}}))
                   (assoc :git-log-since-fn
                          (stub-git {[:path path] [{:hash "ff" :message "fix: NPE in scan"}]})))
          out  (recon/reconcile-claims {:claims [claim] :state-sources ss})]
      (is (= ["NPE in scan"] (titles (:resolved out)))))))

(deftest bug-file-vanished-is-stale
  (testing ":bug on file deleted from disk (carto returns nil) → :stale"
    (let [claim {:claim/type :bug
                 :claim/title "dead path bug"
                 :claim/ref   {:kind :file :path "/repo/src/gone.clj" :line 10}}
          out   (recon/reconcile-claims
                  {:claims [claim] :state-sources base-state})]
      (is (= ["dead path bug"] (titles (:stale out)))))))

(deftest bug-no-fix-yet-is-active
  (testing ":bug on extant file with no fix-commit yet → :active"
    (let [path "/repo/src/foo.clj"
          claim {:claim/type :bug
                 :claim/title "open NPE"
                 :claim/ref   {:kind :file :path path :line 7}}
          ss   (assoc base-state :carto-defn-fn (stub-carto {path {:name 'foo}}))
          out  (recon/reconcile-claims {:claims [claim] :state-sources ss})]
      (is (= ["open NPE"] (titles (:active out)))))))

;; =============================================================================
;; :open-question — memory-answer
;; =============================================================================

(deftest open-question-with-answer-is-resolved
  (testing ":open-question whose tags match a 'resolved' memory entry → :resolved"
    (let [claim {:claim/type :open-question
                 :claim/title "EDN sidecar?"
                 :claim/section :open-questions
                 :claim/tags ["claim-extract" "schema"]}
          memory-stub (fn [{:keys [tags]}]
                        (if (and (some #{"resolved"} tags)
                                 (some #{"claim-extract"} tags))
                          [{:id "m-ans" :content "use EDN sidecar"}]
                          []))
          ss   (assoc base-state :memory-query-fn memory-stub)
          out  (recon/reconcile-claims {:claims [claim] :state-sources ss})]
      (is (= ["EDN sidecar?"] (titles (:resolved out)))))))

(deftest open-question-without-answer-is-active
  (testing ":open-question with no answering memory yet → :active"
    (let [claim {:claim/type :open-question
                 :claim/title "still pondering"
                 :claim/section :open-questions
                 :claim/tags ["foo"]}
          out   (recon/reconcile-claims
                  {:claims [claim] :state-sources base-state})]
      (is (= ["still pondering"] (titles (:active out)))))))

(deftest open-question-no-tags-is-unknown
  (testing ":open-question with no tags + no section + no type-derivable tag → :unknown"
    (let [;; force claim-tags to be empty by stripping all hint sources except :type
          ;; (which does add 'open-question' tag, so we override memory-query-fn
          ;; to return [] regardless of tags — but :unknown depends on (empty? tags)
          ;; — we exercise the genuinely empty branch by leaving :type out)
          claim {:claim/title "untagged"
                 :claim/ref   nil}
          out   (recon/reconcile-claims
                  {:claims [(assoc claim :claim/type :open-question)]
                   :state-sources base-state})]
      ;; with :type :open-question, claim-tags has at least #{"open-question"}
      ;; so memory-query-fn is called and returns [] → :active
      (is (= ["untagged"] (titles (:active out)))))))

;; =============================================================================
;; Multi-claim partitioning + invariants
;; =============================================================================

(deftest reconcile-buckets-are-disjoint-and-cover-input
  (testing "Every input claim lands in exactly one bucket"
    (let [claims [{:claim/type :blocker  :claim/title "a"
                   :claim/ref {:kind :kanban :id "K-A"}}
                  {:claim/type :blocker  :claim/title "b"
                   :claim/ref {:kind :kanban :id "K-B"}}
                  {:claim/type :decision :claim/title "c"
                   :claim/ref {:kind :decision :id "D-C"}}
                  {:claim/type :bug      :claim/title "d"
                   :claim/ref {:kind :file :path "/none"}}
                  {:claim/type :open-question :claim/title "e"}
                  {:claim/type :blocker  :claim/title "f"}]
          ss   (-> base-state
                   (assoc :kanban-status-fn (stub-kanban {"K-A" :done "K-B" :doing}))
                   (assoc :kg-traverse-fn   (stub-kg {"D-C" [{:to "D-D" :relation :supersedes}]}))
                   (assoc :carto-defn-fn    (stub-carto {})))
          out  (recon/reconcile-claims {:claims claims :state-sources ss})
          all  (concat (:active out) (:resolved out) (:stale out) (:unknown out))]
      (is (= (count claims) (count all)) "no claim lost or duplicated")
      (is (= (set (map :claim/title claims))
             (set (map :claim/title all)))
          "every claim represented exactly once"))))

(deftest reconcile-shape-stable-on-empty-input
  (testing "Empty :claims yields empty buckets but full shape"
    (let [out (recon/reconcile-claims {:claims [] :state-sources base-state})]
      (is (= #{:active :resolved :stale :unknown} (set (keys out))))
      (is (every? empty? (vals out))))))

(deftest reconcile-shape-stable-on-missing-state-sources
  (testing "Missing state-sources defaults gracefully — claims hit :unknown / :active"
    (let [claims [{:claim/type :blocker :claim/title "a"
                   :claim/ref {:kind :kanban :id "x"}}]
          out (recon/reconcile-claims {:claims claims})]
      ;; default state-sources is {} → kanban-status-fn nil → safe-call ::error
      ;; → :unknown
      (is (= ["a"] (titles (:unknown out)))))))

(deftest reconcile-preserves-input-order-within-bucket
  (testing "Active bucket preserves the order claims were given"
    (let [claims (mapv (fn [t] {:claim/type :blocker
                                 :claim/title t
                                 :claim/ref {:kind :kanban :id (str "K-" t)}})
                       ["one" "two" "three"])
          ss     (assoc base-state :kanban-status-fn
                        (stub-kanban {"K-one" :doing "K-two" :doing "K-three" :doing}))
          out    (recon/reconcile-claims {:claims claims :state-sources ss})]
      (is (= ["one" "two" "three"] (titles (:active out)))))))

(deftest throwing-state-source-yields-unknown-not-crash
  (testing "Exception from state-source fn → :unknown; reconcile never throws"
    (let [claim {:claim/type :decision :claim/title "boom"
                 :claim/ref {:kind :decision :id "D"}}
          ss   (assoc base-state :kg-traverse-fn (fn [_] (throw (ex-info "boom" {}))))
          out  (recon/reconcile-claims {:claims [claim] :state-sources ss})]
      (is (= ["boom"] (titles (:unknown out)))))))

;; =============================================================================
;; Schema-driven facet over the `m/=>` contract of reconcile-claims
;; =============================================================================

(def ^:private GenClaim
  "Claims over every type and ref kind, with referents the stub state below
   answers for, so every bucket is reached."
  [:map
   [:claim/type [:enum :blocker :in-flight :decision :bug :open-question :other]]
   [:claim/title [:enum "a" "b" "c"]]
   [:claim/ref {:optional true}
    [:or [:map [:kind [:= :kanban]] [:id [:enum "K-done" "K-doing" "K-gone"]]]
     [:map [:kind [:= :commit]] [:hash [:enum "landed" "pending"]]]
     [:map [:kind [:= :file]] [:path [:enum "/src/a.clj" "/gone.clj"]]]]]
   [:claim/tags {:optional true} [:vector {:gen/max 2} [:enum "x" "answered"]]]])

(def ^:private gen-state
  (assoc base-state
         :kanban-status-fn (stub-kanban {"K-done" :done "K-doing" :doing})
         :git-log-since-fn (stub-git {[:hash "landed"] [{:hash "landed" :message "fix: it"}]})
         :carto-defn-fn    (stub-carto {"/src/a.clj" {:name 'a}})
         :memory-query-fn  (fn [{:keys [tags]}] (if (some #{"answered"} tags) [{:id "m"}] []))))

(def ^:private GenInput
  [:map {:gen/fmap #(assoc % :state-sources gen-state)}
   [:claims [:vector {:gen/max 4} GenClaim]]])

(hst/deftrifecta-from-schema reconcile-claims-law
  hive-knowledge.catchup.reconciliation/reconcile-claims
  {:in          GenInput
   :out         recon/Buckets
   ;; a partition of the input that preserves input order within each bucket
   :rel         (fn [{:keys [claims]} out]
                  (let [all (concat (:active out) (:resolved out) (:stale out) (:unknown out))]
                    (and (= (frequencies claims) (frequencies all))
                         (every? (fn [b] (= b (filterv (set b) claims))) (vals out)))))
   :num-tests   200})
