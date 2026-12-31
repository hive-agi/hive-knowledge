;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.kanban.epic-property-test
  "Property-based tests for epic cascade activation (Vulcan Phase 1).

   Uses hive-test generators and property macros to verify algebraic
   properties: totality, partition invariants, idempotency, complement.

   Mocks the late-bound Chroma/KG functions by alter-var-root on the private
   epic/resolve-api!, so the pure cascade logic is tested in isolation. The
   mock must return what resolve-api! returns — a Result — and must stub the
   symbols epic.clj actually resolves. Drift in either is silent: every
   late-bound call resolves to nil and the properties fail as plain false.

   cascade-to-doing! returns CascadeOutcome ADT (not plain maps).

   NOTE: prop/for-all does NOT support dependent bindings (unlike gen/let).
   Where we need same-length vectors, we wrap in gen/let and destructure."
  (:require [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-dsl.adt :refer [adt-case]]
            [hive-test.generators.core :as gen-core]
            [hive-test.generators.kg :as gen-kg]
            [hive-knowledge.kanban.domain :as domain]
            [hive-knowledge.kanban.epic :as epic]
            [hive-dsl.result :as r]))

;; =============================================================================
;; Domain Generators — kanban task & edge shapes
;; =============================================================================

(def gen-task-id
  "Generator for kanban task IDs (timestamp-based format)."
  (gen/fmap #(str "task-" %) (gen/fmap str gen/uuid)))

(def gen-status
  "Generator for valid kanban statuses."
  (gen/elements ["todo" "doing" "review" "done"]))

(def gen-base-tags
  "Generator for non-epic kanban tags."
  (gen/vector (gen/elements ["kanban" "todo" "doing" "priority-high"
                             "priority-medium" "priority-low"
                             "scope:project:test"])
              1 4))

(def gen-epic-tags
  "Generator for tags that include 'epic'."
  (gen/fmap #(conj % "epic") gen-base-tags))

(def gen-task-content
  "Generator for task content map."
  (gen/let [title    gen-core/gen-non-blank-string
            status   gen-status
            priority (gen/elements ["high" "medium" "low"])]
    {:title    title
     :status   status
     :priority priority}))

(def gen-chroma-entry
  "Generator for a Chroma entry map (as returned by get-entry-by-id)."
  (gen/let [content gen-task-content
            tags    gen-base-tags]
    {:content content
     :tags    tags}))

(def gen-epic-entry
  "Generator for an epic Chroma entry."
  (gen/let [content gen-task-content
            tags    gen-epic-tags]
    {:content (assoc content :status "todo")
     :tags    tags}))

(def gen-child-entry-todo
  "Generator for a todo child entry."
  (gen/let [content gen-task-content
            tags    gen-base-tags]
    {:content (assoc content :status "todo")
     :tags    tags}))

(def gen-child-entry-any
  "Generator for a child entry with any status."
  (gen/let [content gen-task-content
            tags    gen-base-tags]
    {:content content
     :tags    tags}))

(def gen-cascade-relation
  "Generator for relations that trigger cascade (depends-on, derived-from)."
  (gen/elements [:depends-on :derived-from]))

(def gen-non-cascade-relation
  "Generator for relations that do NOT trigger cascade."
  (gen/elements [:implements :supersedes :refines :contradicts :applies-to :co-accessed]))

(defn gen-edge
  "Generator for a single KG edge with given from/to/relation."
  [from to relation]
  (gen/let [confidence gen-kg/gen-confidence]
    {:kg-edge/from       from
     :kg-edge/to         to
     :kg-edge/relation   relation
     :kg-edge/confidence confidence}))

;; =============================================================================
;; Composite generators — same-length vectors via gen/let
;; =============================================================================

(defn gen-children-with-edges
  "Generate child-ids paired with KG edges (same length). Uses gen/let for deps."
  [epic-id-gen min-n max-n]
  (gen/let [epic-id   epic-id-gen
            child-ids (gen/vector gen-task-id min-n max-n)
            relations (gen/vector gen-kg/gen-relation (count child-ids))]
    {:epic-id   epic-id
     :child-ids child-ids
     :relations relations}))

(defn gen-children-with-entries
  "Generate child-ids paired with entries (same length)."
  [min-n max-n]
  (gen/let [child-ids (gen/vector gen-task-id min-n max-n)
            entries   (gen/vector gen-child-entry-any (count child-ids))]
    {:child-ids child-ids
     :entries   entries}))

(defn gen-children-with-statuses
  "Generate child-ids paired with status strings (same length)."
  [min-n max-n]
  (gen/let [child-ids (gen/vector gen-task-id min-n max-n)
            statuses  (gen/vector gen-status (count child-ids))]
    {:child-ids child-ids
     :statuses  statuses}))

;; =============================================================================
;; Mock Infrastructure — deterministic Chroma/KG stubs
;; =============================================================================

(defn- make-mock-resolver
  "Build a mock epic/resolve-api! returning fake Chroma/KG fns backed by the
   provided atom stores.

   Mirrors the real resolve-api! contract exactly: a Result, not a bare fn.
   Call sites read it as (:ok (resolve-api! 'sym)), so a bare fn resolves to
   nil and every late-bound call is silently skipped."
  [entry-store-atom edge-store-atom]
  (fn [sym]
    (if-let [f (case (str sym)
                 "hive-mcp.vectordb.facade/get-entry-by-id"
                 (fn [id] (get @entry-store-atom id))

                 "hive-mcp.knowledge-graph.edges/get-edges-to"
                 (fn [id]
                   (filterv #(= id (:kg-edge/to %)) @edge-store-atom))

                 nil)]
      (r/ok f)
      (r/err :kanban/dependency-unavailable {:symbol sym}))))

(def ^:private epic-resolve-var
  "Direct var reference to epic/resolve-api! (private, accessed via #')."
  #'epic/resolve-api!)

(defmacro with-mock-stores
  "Execute body with epic/resolve-api! mocked to use the given stores.
   Uses alter-var-root directly since resolve-api! is private."
  [entry-store edge-store & body]
  `(let [orig# @epic-resolve-var]
     (try
       (alter-var-root epic-resolve-var
                       (constantly (make-mock-resolver ~entry-store ~edge-store)))
       ~@body
       (finally
         (alter-var-root epic-resolve-var (constantly orig#))))))

;; =============================================================================
;; CascadeOutcome ADT helpers — extract fields from ADT values
;; =============================================================================

(defn- cascade-outcome->map
  "Extract cascade metrics from CascadeOutcome ADT into a plain map.
   Normalizes all variants to {:cascaded N :skipped N :errors N}."
  [outcome]
  (adt-case domain/CascadeOutcome outcome
            :cascade/success     {:cascaded (:cascaded outcome)
                                  :skipped  (:skipped outcome)
                                  :errors   0}
            :cascade/partial     {:cascaded (:cascaded outcome)
                                  :skipped  (:skipped outcome)
                                  :errors   (:errors outcome)}
            :cascade/no-children {:cascaded 0 :skipped 0 :errors 0}))

;; =============================================================================
;; Totality Properties — functions never throw for valid inputs
;; =============================================================================

(defspec epic-task?-total 200
  (prop/for-all [task-id gen-task-id
                 entry   (gen/one-of [gen-chroma-entry gen-epic-entry])]
                (let [store (atom {task-id entry})]
                  (with-mock-stores store (atom [])
                    (boolean? (epic/epic-task? task-id))))))

(defspec epic-task?-missing-total 100
  (prop/for-all [task-id gen-task-id]
                (with-mock-stores (atom {}) (atom [])
                  (false? (epic/epic-task? task-id)))))

(defspec find-child-task-ids-total 200
  (prop/for-all [data (gen-children-with-edges gen-task-id 0 10)]
                (let [{:keys [epic-id child-ids relations]} data
                      edges (mapv (fn [cid rel]
                                    {:kg-edge/from cid :kg-edge/to epic-id :kg-edge/relation rel})
                                  child-ids relations)]
                  (with-mock-stores (atom {}) (atom edges)
                    (vector? (epic/find-child-task-ids epic-id))))))

(defspec find-movable-children-total 200
  (prop/for-all [data (gen-children-with-entries 0 10)]
                (let [{:keys [child-ids entries]} data
                      store (atom (zipmap child-ids entries))]
                  (with-mock-stores store (atom [])
                    (vector? (epic/find-movable-children child-ids))))))

(defspec cascade-to-doing!-total 100
  (prop/for-all [epic-id gen-task-id
                 data    (gen-children-with-entries 0 5)]
                (let [{:keys [child-ids entries]} data
                      edges       (mapv (fn [cid]
                                          {:kg-edge/from cid :kg-edge/to epic-id
                                           :kg-edge/relation :depends-on})
                                        child-ids)
                      entry-store (atom (zipmap child-ids entries))
                      edge-store  (atom edges)
                      move-fn     (fn [_params] {:type "text" :text "ok"})]
                  (with-mock-stores entry-store edge-store
                    (let [result (epic/cascade-to-doing! epic-id "/tmp" move-fn)
                          m      (cascade-outcome->map result)]
                      (and (domain/cascade-outcome? result)
                           (nat-int? (:cascaded m))
                           (nat-int? (:skipped m))
                           (nat-int? (:errors m))))))))

;; =============================================================================
;; Complement Property — epic tag ↔ epic-task? true
;; =============================================================================

(defspec epic-tag-implies-epic-task 200
  (prop/for-all [task-id gen-task-id
                 entry   gen-epic-entry]
                (let [store (atom {task-id entry})]
                  (with-mock-stores store (atom [])
                    (true? (epic/epic-task? task-id))))))

(defspec no-epic-tag-implies-not-epic 200
  (prop/for-all [task-id gen-task-id
                 entry   gen-chroma-entry]
                (let [store (atom {task-id entry})]
                  (with-mock-stores store (atom [])
                    (false? (epic/epic-task? task-id))))))

;; =============================================================================
;; Edge Filter Property — only cascade-relations contribute children
;; =============================================================================

(defspec only-cascade-relations-yield-children 200
  (prop/for-all [epic-id  gen-task-id
                 child-id gen-task-id
                 relation gen-cascade-relation]
                (let [edges [{:kg-edge/from child-id :kg-edge/to epic-id :kg-edge/relation relation}]]
                  (with-mock-stores (atom {}) (atom edges)
                    (contains? (set (epic/find-child-task-ids epic-id)) child-id)))))

(defspec non-cascade-relations-excluded 200
  (prop/for-all [epic-id  gen-task-id
                 child-id gen-task-id
                 relation gen-non-cascade-relation]
                (let [edges [{:kg-edge/from child-id :kg-edge/to epic-id :kg-edge/relation relation}]]
                  (with-mock-stores (atom {}) (atom edges)
                    (empty? (epic/find-child-task-ids epic-id))))))

;; =============================================================================
;; Movable Filter Property — only "todo" children pass through
;; =============================================================================

(defspec only-todo-children-movable 200
  (prop/for-all [data (gen-children-with-statuses 1 8)]
                (let [{:keys [child-ids statuses]} data
                      entries (mapv (fn [s] {:content {:title "t" :status s} :tags ["kanban"]})
                                    statuses)
                      store   (atom (zipmap child-ids entries))]
                  (with-mock-stores store (atom [])
                    (let [movable (epic/find-movable-children child-ids)]
                      (every? #(= "todo" (:status %)) movable))))))

(defspec todo-count-matches-movable-count 200
  (prop/for-all [data (gen-children-with-statuses 1 8)]
                (let [{:keys [child-ids statuses]} data
                      entries   (mapv (fn [s] {:content {:title "t" :status s} :tags ["kanban"]})
                                      statuses)
                      store     (atom (zipmap child-ids entries))
                      expected  (count (filter #(= "todo" %) statuses))]
                  (with-mock-stores store (atom [])
                    (= expected (count (epic/find-movable-children child-ids)))))))

;; =============================================================================
;; Partition Invariant — cascaded + errors = movable, skipped = total - movable
;; =============================================================================

(defspec cascade-partition-invariant 100
  (prop/for-all [epic-id gen-task-id
                 data    (gen-children-with-statuses 1 6)]
                (let [{:keys [child-ids statuses]} data
                      entries     (mapv (fn [s] {:content {:title "t" :status s} :tags ["kanban"]})
                                        statuses)
                      edges       (mapv (fn [cid]
                                          {:kg-edge/from cid :kg-edge/to epic-id
                                           :kg-edge/relation :depends-on})
                                        child-ids)
                      entry-store (atom (zipmap child-ids entries))
                      edge-store  (atom edges)
                      move-fn     (fn [_] {:type "text" :text "ok"})
                      todo-count  (count (filter #(= "todo" %) statuses))
                      total       (count child-ids)]
                  (with-mock-stores entry-store edge-store
                    (let [result (epic/cascade-to-doing! epic-id "/tmp" move-fn)
                          {:keys [cascaded skipped errors]} (cascade-outcome->map result)]
                      (and (= (+ cascaded errors) todo-count)
                           (= skipped (- total todo-count))))))))

;; =============================================================================
;; Error Isolation Property — failing moves don't block siblings
;; =============================================================================

(defspec error-isolation 100
  (prop/for-all [epic-id   gen-task-id
                 child-ids (gen/vector gen-task-id 2 6)]
                (let [entries     (mapv (fn [_] {:content {:title "t" :status "todo"} :tags ["kanban"]})
                                        child-ids)
                      edges       (mapv (fn [cid]
                                          {:kg-edge/from cid :kg-edge/to epic-id
                                           :kg-edge/relation :depends-on})
                                        child-ids)
                      entry-store (atom (zipmap child-ids entries))
                      edge-store  (atom edges)
                      exploding-fn (fn [_] (throw (ex-info "boom" {})))]
                  (with-mock-stores entry-store edge-store
                    (let [result (epic/cascade-to-doing! epic-id "/tmp" exploding-fn)
                          {:keys [cascaded errors]} (cascade-outcome->map result)]
                      (and (zero? cascaded)
                           (= errors (count child-ids))))))))

;; =============================================================================
;; Idempotency — same inputs produce same results
;; =============================================================================

(defspec cascade-deterministic 100
  (prop/for-all [epic-id gen-task-id
                 data    (gen-children-with-statuses 0 5)]
                (let [{:keys [child-ids statuses]} data
                      entries     (mapv (fn [s] {:content {:title "t" :status s} :tags ["kanban"]})
                                        statuses)
                      edges       (mapv (fn [cid]
                                          {:kg-edge/from cid :kg-edge/to epic-id
                                           :kg-edge/relation :depends-on})
                                        child-ids)
                      make-stores (fn []
                                    [(atom (zipmap child-ids entries))
                                     (atom edges)])
                      move-fn     (fn [_] {:type "text" :text "ok"})
                      [es1 ks1]   (make-stores)
                      [es2 ks2]   (make-stores)
                      r1 (with-mock-stores es1 ks1
                           (cascade-outcome->map (epic/cascade-to-doing! epic-id "/tmp" move-fn)))
                      r2 (with-mock-stores es2 ks2
                           (cascade-outcome->map (epic/cascade-to-doing! epic-id "/tmp" move-fn)))]
                  (= r1 r2))))

;; =============================================================================
;; No Recursion Property — non-epic children don't re-trigger cascade
;; =============================================================================

(defspec non-epic-children-no-recursion 100
  (prop/for-all [epic-id   gen-task-id
                 child-ids (gen/vector gen-task-id 1 5)]
                (let [entries     (mapv (fn [_] {:content {:title "child" :status "todo"}
                                                 :tags    ["kanban" "todo"]})
                                        child-ids)
                      edges       (mapv (fn [cid]
                                          {:kg-edge/from cid :kg-edge/to epic-id
                                           :kg-edge/relation :depends-on})
                                        child-ids)
                      call-count  (atom 0)
                      entry-store (atom (zipmap child-ids entries))
                      edge-store  (atom edges)
                      move-fn     (fn [_] (swap! call-count inc) {:type "text" :text "ok"})]
                  (with-mock-stores entry-store edge-store
                    (epic/cascade-to-doing! epic-id "/tmp" move-fn)
                    (= @call-count (count child-ids))))))
