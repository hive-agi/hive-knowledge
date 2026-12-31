(ns hive-knowledge.kanban.domain-test
  "Property-based tests for kanban domain pure logic.

   Targets:
     classify-move     (TaskStatus × TaskKind → MoveEffect)
     resolve-task-kind (tags → TaskKind)

   Properties:
     P1-totality         — never throws for valid inputs
     P3-complement       — output variants are mutually exclusive
     P-ADT-completeness  — output always has :adt/type + :adt/variant in valid set
     P-exhaustive        — all output variants are reachable

   Uses hive-test generators + hive-dsl.adt."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.generators.core :as gen-core]
            [hive-knowledge.kanban.domain :as domain]))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-task-id
  "Generator for kanban task IDs."
  (gen/fmap #(str "task-" %) gen-core/gen-uuid-str))

(def gen-valid-status
  "Generator for valid kanban status strings."
  (gen/elements ["todo" "doing" "review" "done"]))

(def gen-invalid-status
  "Generator for status strings NOT in the valid set."
  (gen/such-that
   #(not (contains? #{"todo" "doing" "review" "done"} %))
   gen/string-alphanumeric
   100))

(def gen-absent-status
  "Generator for an update that carries NO status transition."
  (gen/elements [nil "" "   "]))

(def gen-any-status
  "Generator mixing valid, invalid and absent statuses."
  (gen/one-of [gen-valid-status gen-invalid-status gen-absent-status]))

(def gen-task-kind
  "Generator for TaskKind ADT values."
  (gen/elements [(domain/task-kind :task/regular)
                 (domain/task-kind :task/epic)
                 (domain/task-kind :task/milestone)]))

(def gen-tag-string
  "Generator for realistic tag strings."
  (gen/elements ["kanban" "todo" "doing" "priority-high" "priority-low"
                 "scope:project:test" "epic" "milestone" "feature"
                 "bug" "chore" "urgent"]))

(def gen-tags
  "Generator for tag vectors (0-6 tags)."
  (gen/vector gen-tag-string 0 6))

(def gen-tags-with-epic
  "Generator for tags guaranteed to contain 'epic'."
  (gen/fmap #(vec (distinct (conj % "epic")))
            (gen/vector gen-tag-string 0 4)))

(def gen-tags-with-milestone
  "Generator for tags containing 'milestone' but NOT 'epic'."
  (gen/fmap (fn [tags]
              (vec (distinct (conj (filterv #(not= "epic" %) tags) "milestone"))))
            (gen/vector gen-tag-string 0 4)))

(def gen-tags-regular
  "Generator for tags with neither 'epic' nor 'milestone'."
  (gen/fmap (fn [tags]
              (filterv #(and (not= "epic" %) (not= "milestone" %)) tags))
            (gen/vector gen-tag-string 0 6)))

;; =============================================================================
;; classify-move properties
;; =============================================================================

;; --- P1-totality: classify-move never throws for any valid input ---

(defspec classify-move-P1-totality-valid-status 200
  (prop/for-all [task-id   gen-task-id
                 status    gen-valid-status
                 task-kind gen-task-kind]
    (domain/move-effect? (domain/classify-move task-id status task-kind))))

(defspec classify-move-P1-totality-invalid-status 200
  (prop/for-all [task-id   gen-task-id
                 status    gen-invalid-status
                 task-kind gen-task-kind]
    (domain/move-effect? (domain/classify-move task-id status task-kind))))

;; --- P-ADT-completeness: output always has :adt/type + :adt/variant in valid set ---

(defspec classify-move-ADT-completeness 200
  (prop/for-all [task-id   gen-task-id
                 status    gen-any-status
                 task-kind gen-task-kind]
    (let [result (domain/classify-move task-id status task-kind)]
      (and (= :MoveEffect (:adt/type result))
           (contains? (:variants domain/MoveEffect) (:adt/variant result))))))

;; --- P3-complement: output variant is exactly one of the three ---

(defspec classify-move-P1-totality-absent-status 200
  (prop/for-all [task-id   gen-task-id
                 status    gen-absent-status
                 task-kind gen-task-kind]
    (let [result (domain/classify-move task-id status task-kind)]
      (and (domain/move-effect? result)
           (= :move/none (:adt/variant result))))))

(defspec classify-move-P3-complement 200
  (prop/for-all [task-id   gen-task-id
                 status    gen-any-status
                 task-kind gen-task-kind]
    (let [result  (domain/classify-move task-id status task-kind)
          variant (:adt/variant result)
          all-variants #{:move/standard :move/cascade :move/done-history :move/none}]
      (and (contains? all-variants variant)
           (= 1 (count (filter #(= variant %) all-variants)))))))

;; --- P-exhaustive: all three MoveEffect variants are reachable ---

(deftest classify-move-P-exhaustive
  (testing "done status → :move/done-history"
    (let [result (domain/classify-move "t1" "done" (domain/task-kind :task/regular))]
      (is (= :move/done-history (:adt/variant result)))))

  (testing "doing + epic → :move/cascade"
    (let [result (domain/classify-move "t1" "doing" (domain/task-kind :task/epic))]
      (is (= :move/cascade (:adt/variant result)))))

  (testing "doing + regular → :move/standard"
    (let [result (domain/classify-move "t1" "doing" (domain/task-kind :task/regular))]
      (is (= :move/standard (:adt/variant result)))))

  (testing "review → :move/standard"
    (let [result (domain/classify-move "t1" "review" (domain/task-kind :task/regular))]
      (is (= :move/standard (:adt/variant result)))))

  (testing "todo → :move/standard"
    (let [result (domain/classify-move "t1" "todo" (domain/task-kind :task/regular))]
      (is (= :move/standard (:adt/variant result)))))

  (testing "unknown status → graceful degradation to :move/standard"
    (let [result (domain/classify-move "t1" "bogus" (domain/task-kind :task/regular))]
      (is (= :move/standard (:adt/variant result)))))

  (testing "nil status (a content-only update) → :move/none"
    (let [result (domain/classify-move "t1" nil (domain/task-kind :task/regular))]
      (is (= :move/none (:adt/variant result)))))

  (testing "blank status → :move/none"
    (let [result (domain/classify-move "t1" "   " (domain/task-kind :task/regular))]
      (is (= :move/none (:adt/variant result))))))

;; --- Structural: done-history carries task-id, cascade carries epic-id ---

(defspec classify-move-done-carries-task-id 200
  (prop/for-all [task-id   gen-task-id
                 task-kind gen-task-kind]
    (let [result (domain/classify-move task-id "done" task-kind)]
      (= task-id (:task-id result)))))

(defspec classify-move-cascade-carries-epic-id 200
  (prop/for-all [task-id gen-task-id]
    (let [result (domain/classify-move task-id "doing" (domain/task-kind :task/epic))]
      (= task-id (:epic-id result)))))

(defspec classify-move-standard-carries-task-id 200
  (prop/for-all [task-id gen-task-id
                 status  (gen/elements ["todo" "review"])]
    (let [result (domain/classify-move task-id status (domain/task-kind :task/regular))]
      (= task-id (:task-id result)))))

;; --- done-history is kind-independent (all kinds produce same variant) ---

(defspec classify-move-done-is-kind-independent 200
  (prop/for-all [task-id   gen-task-id
                 task-kind gen-task-kind]
    (= :move/done-history
       (:adt/variant (domain/classify-move task-id "done" task-kind)))))

;; --- cascade only for epic + doing ---

(defspec classify-move-cascade-only-epic-doing 200
  (prop/for-all [task-id   gen-task-id
                 status    gen-valid-status
                 task-kind gen-task-kind]
    (let [result (domain/classify-move task-id status task-kind)]
      (if (= :move/cascade (:adt/variant result))
        (and (= "doing" status)
             (= :task/epic (:adt/variant task-kind)))
        true))))

;; =============================================================================
;; resolve-task-kind properties
;; =============================================================================

;; --- P1-totality: resolve-task-kind never throws ---

(defspec resolve-task-kind-P1-totality 200
  (prop/for-all [tags gen-tags]
    (domain/task-kind? (domain/resolve-task-kind tags))))

(defspec resolve-task-kind-P1-totality-empty 50
  (prop/for-all [_ (gen/return nil)]
    (domain/task-kind? (domain/resolve-task-kind []))))

;; --- P-ADT-completeness: output has valid :adt/type + :adt/variant ---

(defspec resolve-task-kind-ADT-completeness 200
  (prop/for-all [tags gen-tags]
    (let [result (domain/resolve-task-kind tags)]
      (and (= :TaskKind (:adt/type result))
           (contains? (:variants domain/TaskKind) (:adt/variant result))))))

;; --- P3-complement: exactly one variant ---

(defspec resolve-task-kind-P3-complement 200
  (prop/for-all [tags gen-tags]
    (let [result  (domain/resolve-task-kind tags)
          variant (:adt/variant result)
          all     #{:task/regular :task/epic :task/milestone}]
      (and (contains? all variant)
           (= 1 (count (filter #(= variant %) all)))))))

;; --- P-exhaustive: all three TaskKind variants are reachable ---

(deftest resolve-task-kind-P-exhaustive
  (testing "tags with 'epic' → :task/epic"
    (is (= :task/epic
           (:adt/variant (domain/resolve-task-kind ["kanban" "epic"])))))

  (testing "tags with 'milestone' (no epic) → :task/milestone"
    (is (= :task/milestone
           (:adt/variant (domain/resolve-task-kind ["kanban" "milestone"])))))

  (testing "tags with neither → :task/regular"
    (is (= :task/regular
           (:adt/variant (domain/resolve-task-kind ["kanban" "todo"])))))

  (testing "empty tags → :task/regular"
    (is (= :task/regular
           (:adt/variant (domain/resolve-task-kind []))))))

;; --- epic priority: 'epic' wins even when 'milestone' present ---

(defspec resolve-task-kind-epic-priority 200
  (prop/for-all [tags gen-tags-with-epic]
    (= :task/epic
       (:adt/variant (domain/resolve-task-kind tags)))))

;; --- milestone only when no epic ---

(defspec resolve-task-kind-milestone-without-epic 200
  (prop/for-all [tags gen-tags-with-milestone]
    (= :task/milestone
       (:adt/variant (domain/resolve-task-kind tags)))))

;; --- regular only when neither ---

(defspec resolve-task-kind-regular-fallback 200
  (prop/for-all [tags gen-tags-regular]
    (= :task/regular
       (:adt/variant (domain/resolve-task-kind tags)))))

;; --- complement: epic ↔ ¬epic partition ---

(defspec resolve-task-kind-epic-complement 200
  (prop/for-all [tags gen-tags]
    (let [has-epic? (some #(= "epic" (str %)) tags)
          result    (:adt/variant (domain/resolve-task-kind tags))]
      (if has-epic?
        (= :task/epic result)
        (not= :task/epic result)))))
