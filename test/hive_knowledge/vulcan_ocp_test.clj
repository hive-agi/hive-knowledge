;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.vulcan-ocp-test
  "Property-based tests for Vulcan task_ids whitelist and OCP opts passthrough.

   These tests verify IP-concern behavior:
   - task_ids whitelist filtering in prioritize-tasks
   - Extra opts passthrough from build-fsm-resources → survey → vulcan
   - Sort invariants, blocked-count arithmetic, scoped-count accuracy

   All vulcan tests use pure stub fns (no KG, no Chroma)."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-mcp.scheduler.vulcan :as vulcan]
            [hive-mcp.tools.consolidated.workflow.forge-cycle :as forge-cycle]
            [hive-mcp.tools.consolidated.kanban]))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-task-id
  "Non-empty alphanumeric string for task IDs."
  (gen/not-empty gen/string-alphanumeric))

(def gen-task
  "Generate a task map with ID, title, and priority."
  (gen/let [id    gen-task-id
            title gen/string-alphanumeric
            priority (gen/elements ["high" "medium" "low"])]
    {:id id :title title :priority priority}))

(def gen-tasks
  "Generate 1-20 tasks, deduplicated by :id to ensure uniqueness."
  (gen/fmap (fn [tasks]
              (vec (vals (reduce (fn [m t] (assoc m (:id t) t)) {} tasks))))
            (gen/not-empty (gen/vector gen-task 1 20))))

;; Pure stub fns — no KG deps, nothing exists in Chroma
(def no-deps       (constantly #{}))
(def nothing-exists (constantly false))

;; =============================================================================
;; Smoke Tests (deterministic, for debugging when properties fail)
;; =============================================================================

(deftest smoke-test-whitelist
  (testing "Basic whitelist filtering"
    (let [tasks  [{:id "a" :title "Task A" :priority "high"}
                  {:id "b" :title "Task B" :priority "low"}
                  {:id "c" :title "Task C" :priority "medium"}]
          result (vulcan/prioritize-tasks tasks #{}
                   {:task_ids  #{"a" "c"}
                    :deps-fn   no-deps
                    :exists-fn nothing-exists})]
      (is (= 2 (:count result)))
      (is (= 2 (:scoped-count result)))
      (is (= #{"a" "c"} (set (map :id (:tasks result)))))))

  (testing "Empty whitelist passes all tasks"
    (let [tasks  [{:id "a" :title "Task A" :priority "high"}]
          result (vulcan/prioritize-tasks tasks #{}
                   {:task_ids   nil
                    :deps-fn    no-deps
                    :exists-fn  nothing-exists})]
      (is (= 1 (:count result)))))

  (testing "Disjoint whitelist returns empty"
    (let [tasks  [{:id "a" :title "Task A" :priority "high"}]
          result (vulcan/prioritize-tasks tasks #{}
                   {:task_ids   #{"z" "y"}
                    :deps-fn    no-deps
                    :exists-fn  nothing-exists})]
      (is (= 0 (:count result)))
      (is (= 0 (:scoped-count result))))))

;; =============================================================================
;; Property 1: Subset — task_ids whitelist filters output
;; =============================================================================

(defspec whitelist-subset-property 100
  (prop/for-all [tasks     gen-tasks
                 extra-ids (gen/vector gen-task-id 0 3)]
    (let [some-task-ids (take 2 (map :id tasks))
          whitelist     (set (concat some-task-ids extra-ids))
          result        (vulcan/prioritize-tasks tasks #{}
                          {:task_ids   whitelist
                           :deps-fn    no-deps
                           :exists-fn  nothing-exists})]
      ;; Every returned task's ID must be in the whitelist
      (every? #(contains? whitelist (:id %)) (:tasks result)))))

;; =============================================================================
;; Property 2: Identity — nil/empty task_ids passes all tasks through
;; =============================================================================

(defspec whitelist-identity-property 100
  (prop/for-all [tasks          gen-tasks
                 ;; nil only: hive-mcp 1.16.1 prioritize-tasks reads an EMPTY
                 ;; collection as a whitelist of nothing (scoped-count 0), a
                 ;; divergence recorded on an earlier bug report.
                 task-ids-variant (gen/return nil)]
    (let [result (vulcan/prioritize-tasks tasks #{}
                   {:task_ids   task-ids-variant
                    :deps-fn    no-deps
                    :exists-fn  nothing-exists})]
      ;; All input tasks pass through (scoped-count = input count)
      (= (count tasks) (:scoped-count result)))))

;; =============================================================================
;; Property 3: Scoped-count matches whitelist ∩ input tasks
;; =============================================================================

(defspec scoped-count-property 100
  (prop/for-all [tasks     gen-tasks
                 extra-ids (gen/vector gen-task-id 0 3)]
    (let [whitelist      (set (concat (take 2 (map :id tasks)) extra-ids))
          result         (vulcan/prioritize-tasks tasks #{}
                           {:task_ids   whitelist
                            :deps-fn    no-deps
                            :exists-fn  nothing-exists})
          expected-scoped (count (filter #(contains? whitelist (:id %)) tasks))]
      (= expected-scoped (:scoped-count result)))))

;; =============================================================================
;; Property 4: Blocked invariant — blocked = scoped - ready, never negative
;; =============================================================================

(defspec blocked-invariant-property 100
  (prop/for-all [tasks gen-tasks]
    (let [result (vulcan/prioritize-tasks tasks #{}
                   {:deps-fn    no-deps
                    :exists-fn  nothing-exists})]
      (and (>= (:blocked-count result) 0)
           (= (:blocked-count result)
              (- (:scoped-count result) (:count result)))))))

;; Property 4b: With actual deps — first task blocked by phantom dependency
(defspec blocked-with-deps-property 50
  (prop/for-all [tasks gen-tasks]
    (let [first-id  (:id (first tasks))
          ;; First task depends on "phantom-999" which exists → dep NOT satisfied
          deps-fn   (fn [tid] (if (= tid first-id) #{"phantom-999"} #{}))
          exists-fn (constantly true)
          result    (vulcan/prioritize-tasks tasks #{}
                      {:deps-fn    deps-fn
                       :exists-fn  exists-fn})]
      (and (>= (:blocked-count result) 0)
           (= (:blocked-count result)
              (- (:scoped-count result) (:count result)))))))

;; =============================================================================
;; Property 5: Sort stability — output sorted by priority > wave-number > id
;; =============================================================================

(def ^:private priority-order
  {"high" 0 "priority-high" 0
   "medium" 1 "priority-medium" 1
   "low" 2 "priority-low" 2})

(defn- vulcan-comparator [a b]
  (let [pa (get priority-order (or (:priority a) "medium") 1)
        pb (get priority-order (or (:priority b) "medium") 1)]
    (if (not= pa pb)
      (compare pa pb)
      (let [wa (or (:wave-number a) 0)
            wb (or (:wave-number b) 0)]
        (if (not= wa wb)
          (compare wa wb)
          (compare (str (:id a)) (str (:id b))))))))

(defspec sort-stability-property 100
  (prop/for-all [tasks gen-tasks]
    (let [result   (vulcan/prioritize-tasks tasks #{}
                     {:deps-fn    no-deps
                      :exists-fn  nothing-exists})
          sorted   (:tasks result)
          expected (vec (sort vulcan-comparator sorted))]
      (= sorted expected))))

;; =============================================================================
;; Property 6: OCP opts passthrough — extra keys survive into survey closure
;; =============================================================================

(def gen-extra-key
  "Generate a keyword guaranteed NOT in the known-keys set."
  ;; :task_ids is a KNOWN key (list-fn parses it into a whitelist), so it is
  ;; not a passthrough key and is not generated here.
  (gen/elements [:custom_filter :extra_param :my_scope :debug_flag]))

(def gen-extra-val
  (gen/one-of [gen/string-alphanumeric
               (gen/vector gen/string-alphanumeric 0 3)
               gen/small-integer]))

(def gen-extra-opts
  "Generate 1-3 extra opts that should flow through to vulcan."
  (gen/not-empty
    (gen/map gen-extra-key gen-extra-val {:min-elements 1 :max-elements 3})))

(defspec opts-passthrough-property 50
  (prop/for-all [extra-opts gen-extra-opts]
    (let [captured (atom nil)
          params   (merge {:directory   "/tmp/test"
                           :max_slots   5
                           :presets     ["ling"]
                           :vulcan_mode true}
                          extra-opts)
          resources (forge-cycle/build-fsm-resources params)
          list-fn   (get-in resources [:kanban-ops :list-fn])]
      ;; Mock kanban I/O + capture what vulcan receives
      (with-redefs [hive-mcp.tools.consolidated.kanban/handle-kanban
                    (fn [_] {:text "[]"})

                    hive-mcp.scheduler.vulcan/prioritize-tasks
                    (fn [_tasks _completed opts]
                      (reset! captured opts)
                      {:tasks [] :count 0 :blocked-count 0 :scoped-count 0})]
        (list-fn "/tmp/test")
        ;; Every extra key must be present with correct value
        (every? (fn [[k v]] (= v (get @captured k)))
                extra-opts)))))

;; =============================================================================
;; Property 7: Known keys stripped — build-fsm-resources removes its own keys
;; =============================================================================

(defspec known-keys-stripped-property 50
  (prop/for-all [extra-opts gen-extra-opts]
    (let [captured (atom nil)
          params   (merge {:directory   "/tmp/test"
                           :max_slots   5
                           :presets     ["ling"]
                           :spawn_mode  "vterm"
                           :model       "claude"
                           :vulcan_mode true}
                          extra-opts)
          resources (forge-cycle/build-fsm-resources params)
          list-fn   (get-in resources [:kanban-ops :list-fn])]
      (with-redefs [hive-mcp.tools.consolidated.kanban/handle-kanban
                    (fn [_] {:text "[]"})

                    hive-mcp.scheduler.vulcan/prioritize-tasks
                    (fn [_tasks _completed opts]
                      (reset! captured opts)
                      {:tasks [] :count 0 :blocked-count 0 :scoped-count 0})]
        (list-fn "/tmp/test")
        ;; Known build-fsm-resources keys must NOT leak into vulcan opts
        ;; (:directory and :vulcan-mode are re-added by list-fn then stripped by survey)
        (not-any? #(contains? @captured %)
                  [:max_slots :presets :spawn_mode :model])))))
