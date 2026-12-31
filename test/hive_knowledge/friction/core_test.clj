;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.friction.core-test
  "Trifecta for the tool-friction pure stratum.

   Schema-synthesized: fingerprint over every FrictionReport is a Fingerprint.
   Hand-written: what a schema cannot state, that identity ignores WHO saw it
   and run-specific ids, and the merge rules for a repeat sighting."
  (:require [clojure.test :refer [deftest testing is]]
            [malli.core :as m]
            [hive-schemas.test :as hst]
            [hive-test.mutation :as mut]
            [hive-knowledge.friction.core :as fc]
            [hive-knowledge.friction.schema :as s]))

(def report
  {:tool "mcp__hive__code" :command "multi" :kind :discoverability
   :cost :detour :observed "Unknown command: multi" :origin :explicit
   :agent-id "coordinator"})

;; =============================================================================
;; Schema-synthesized
;; =============================================================================

;; Every valid report has a well-formed identity. :mutation false: Fingerprint
;; is a scalar :re, so the engine derives no mutants from it; the teeth are
;; below, by hand.
(hst/deftrifecta-from-schema fingerprint-shape
  hive-knowledge.friction.core/fingerprint
  {:in s/FrictionReport
   :out s/Fingerprint
   :mutation false
   :num-tests 200})

(mut/deftest-mutations fingerprint-mutations-are-caught
  hive-knowledge.friction.core/fingerprint
  [["identity includes the reporting agent"
    (fn [r] (subs (str (Math/abs (long (hash [(:tool r) (:command r) (:kind r) (:observed r) (:agent-id r)])))
                       "000000000000") 0 12))]
   ["every report collapses to one identity"
    (fn [_] "000000000000")]]
  (fn []
    (is (= (fc/fingerprint report)
           (fc/fingerprint (assoc report :agent-id "ling-7" :cost :blocked)))
        "who saw it and what it cost are sightings, not identity")
    (is (not= (fc/fingerprint report)
              (fc/fingerprint (assoc report :kind :wrong-doc)))
        "a different kind is a different friction")))

;; =============================================================================
;; Identity
;; =============================================================================

(deftest canonical-tool-strips-only-the-hive-prefix
  (is (= "memory" (fc/canonical-tool "mcp__hive__memory")))
  (is (= "memory" (fc/canonical-tool "memory")))
  (is (= "mcp__pg__query" (fc/canonical-tool "mcp__pg__query"))))

(deftest same-tool-through-two-clients-is-one-friction
  (is (= (fc/fingerprint report)
         (fc/fingerprint (assoc report :tool "code")))))

(deftest run-specific-ids-do-not-split-identity
  (let [a (assoc report :observed "returned {:queued true :task-id atask-9901cb3a-d743-4ad2}")
        b (assoc report :observed "returned {:queued true :task-id atask-11aa22bb-ee33-4f00}")]
    (is (= (fc/fingerprint a) (fc/fingerprint b)))))

(deftest owner-routes-to-the-fixing-repo
  (is (= "hive-carto" (fc/owner-of "mcp__hive__code")))
  (is (= "external"   (fc/owner-of "mcp__pg__query")))
  (is (= "hive-mcp"   (fc/owner-of "something-new")))
  (is (= "mine"       (fc/owner-of "mcp__hive__code" "mine"))))

;; =============================================================================
;; Tags round trip and merge
;; =============================================================================

(deftest stored-tags-read-back-as-a-summary
  (let [sm (fc/entry->summary {:id "e1" :tags (fc/report->tags report)})]
    (is (m/validate s/Summary sm))
    (is (= {:tool-cmd "code/multi" :kind :discoverability :cost :detour
            :count 1 :agents #{"coordinator"} :status :open}
           (dissoc sm :id)))))

(deftest a-repeat-sighting-accumulates
  (let [tags  (fc/report->tags report)
        again (fc/merge-sighting tags (assoc report :agent-id "ling-7" :cost :blocked))
        sm    (fc/entry->summary {:id "e1" :tags again})]
    (is (= 2 (:count sm)))
    (is (= #{"coordinator" "ling-7"} (:agents sm)))
    (is (= :blocked (:cost sm)) "cost rises to the worse of the two")
    (testing "the same agent again adds a sighting, not a second seen tag"
      (let [thrice (fc/merge-sighting again (assoc report :agent-id "ling-7"))]
        (is (= 3 (fc/sighting-count thrice)))
        (is (= 1 (count (filter #{"friction-seen:ling-7"} thrice))))))))

(deftest a-sighting-of-a-fixed-friction-is-a-regression
  (let [fixed (->> (fc/report->tags (assoc report :cost :papercut))
                   (remove #{"friction-status:open"})
                   (cons "friction-status:fixed")
                   vec)
        sm    (fc/entry->summary {:id "e1" :tags (fc/merge-sighting fixed (assoc report :cost :papercut))})]
    (is (= :open (:status sm)) "reopens")
    (is (= :detour (:cost sm)) "escalates one step")))

(deftest escalate-saturates
  (is (= :blocked (fc/escalate :blocked)))
  (is (= :blocked (fc/escalate :detour)))
  (is (= :papercut (fc/escalate :none))))

(deftest praise-never-outranks-friction
  (let [praise {:id "p" :tool-cmd "x" :kind :praise :cost :blocked :count 9 :agents #{"a" "b"} :status :open}
        papercut {:id "f" :tool-cmd "y" :kind :bug :cost :papercut :count 1 :agents #{} :status :open}]
    (is (= ["f" "p"] (mapv :id (fc/rank-summaries [praise papercut]))))))

(deftest invalid-reports-are-explained
  (is (nil? (fc/report-errors report)))
  (is (contains? (fc/report-errors (dissoc report :observed)) :observed))
  (is (contains? (fc/report-errors (assoc report :kind :mood)) :kind)))

(deftest resolution-transition-is-closed-and-preserves-unrelated-tags
  (let [tags (fc/report->tags report)
        resolved (fc/resolve-tags tags {:resolution :duplicate :duplicate-of "e2"
                                        :ref "card-7" :note "same failure"})]
    (is (= :resolved (:status resolved)))
    (is (some #{"friction-status:resolved/duplicate"} (:tags resolved)))
    (is (some #{"friction-duplicate-of:e2"} (:tags resolved)))
    (is (some #{"friction-resolution-ref:card-7"} (:tags resolved)))
    (is (some #{"friction-resolution-note:same failure"} (:tags resolved)))
    (is (some #{"friction-count:1"} (:tags resolved)))
    (is (= :invalid (:status (fc/resolve-tags (:tags resolved) {:resolution :fixed}))))
    (is (= :invalid (:status (fc/resolve-tags tags {:resolution :duplicate}))))
    (is (= :invalid (:status (fc/resolve-tags tags {:resolution :unknown}))))
    (testing "fixed must say where the fix lives: ref and branch"
      (is (= #{:ref :branch} (set (keys (:errors (fc/resolve-tags tags {:resolution :fixed}))))))
      (is (= [:branch] (keys (:errors (fc/resolve-tags tags {:resolution :fixed :ref "c0ffee"})))))
      (let [r (fc/resolve-tags tags {:resolution :fixed :ref "c0ffee" :branch "staging"})]
        (is (some #{"friction-resolution-branch:staging"} (:tags r)))
        (is (some #{"friction-resolution-ref:c0ffee"} (:tags r)))))
    (doseq [reason [:fixed :wontfix :stale :not-reproducible]]
      (let [r (fc/resolve-tags tags (cond-> {:resolution reason}
                                      (= :fixed reason) (assoc :ref "c0ffee" :branch "main")))]
        (is (= :resolved (:status r)))
        (is (some #{(str "friction-status:resolved/" (name reason))} (:tags r)))))))

(deftest a-sighting-of-a-resolved-fixed-friction-reopens-it
  (let [fixed (:tags (fc/resolve-tags (fc/report->tags (assoc report :cost :papercut))
                                      {:resolution :fixed :ref "c0ffee" :branch "main"}))
        sm (fc/entry->summary {:id "e1" :tags (fc/merge-sighting fixed (assoc report :cost :papercut))})]
    (is (= :open (:status sm)))
    (is (= :detour (:cost sm)))))

(deftest a-sighting-follows-the-resolution-it-lands-on
  (let [closed (fn [reason]
                 (:tags (fc/resolve-tags (fc/report->tags (assoc report :cost :papercut))
                                         (cond-> {:resolution reason}
                                           (= :duplicate reason) (assoc :duplicate-of "e2")))))
        after  (fn [reason]
                 (fc/entry->summary {:id "e1" :tags (fc/merge-sighting (closed reason)
                                                                        (assoc report :cost :papercut))}))]
    (testing "stale and not-reproducible: it reproduces, so it reopens without escalating"
      (doseq [reason [:stale :not-reproducible]]
        (is (= :open (:status (after reason))) (name reason))
        (is (= :papercut (:cost (after reason))) (name reason))))
    (testing "wontfix and duplicate: a sighting is counted, the decision stands"
      (doseq [reason [:wontfix :duplicate]]
        (let [sm (after reason)]
          (is (not= :open (:status sm)) (name reason))
          (is (= 2 (:count sm)) (name reason)))))))

(defn resolve-generated-report
  "Exercise the pure transition with an open entry made from a schema-generated report."
  [r]
  (fc/resolve-tags (fc/report->tags r) {:resolution :fixed :ref "c0ffee" :branch "main"}))

(hst/deftrifecta-from-schema resolution-transition-shape
  hive-knowledge.friction.core-test/resolve-generated-report
  {:in s/FrictionReport
   :out [:map [:status [:= :resolved]] [:tags s/Tags]]
   :mutation false
   :num-tests 100})
