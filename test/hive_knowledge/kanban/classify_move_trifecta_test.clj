(ns hive-knowledge.kanban.classify-move-trifecta-test
  "Trifecta for classify-move status normalisation.

   Residual of KANBAN-UPDATE-NPE: the nil guard used (str new-status), so a
   keyword status (:todo) passed it and reached (keyword \"task\" :todo), which
   throws ClassCastException. A keyword, a qualified keyword, a string, nil and
   blank must all classify without throwing, and a keyword must classify the
   same as its string name."
  (:require [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [hive-knowledge.kanban.domain :as domain]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private regular (domain/task-kind :task/regular))
(def ^:private epic    (domain/task-kind :task/epic))

(defn- summarise
  "Project a MoveEffect to the fields the golden pins."
  [effect]
  [(:adt/variant effect) (:new-status effect)])

(def ^:private gen-status
  "Strings, bare keywords, task-qualified keywords, nil and blank."
  (gen/one-of [(gen/elements ["todo" "doing" "review" "done" "bogus"])
               (gen/elements [:todo :doing :review :done :bogus])
               (gen/elements [:task/todo :task/doing :task/done])
               (gen/elements [nil "" "   "])
               (gen/fmap keyword gen/string-alphanumeric)]))

(defn- pre-fix-classify
  "The pre-fix guard: a keyword falls through (str :todo) => \":todo\" into
   (keyword \"task\" ...) with the colon kept, so :todo never reaches :task/todo."
  [task-id new-status _kind]
  (if (str/blank? (str new-status))
    (domain/move-effect :move/none)
    (domain/move-effect :move/standard
                        {:task-id task-id
                         :new-status (keyword "task" (str new-status))})))

(deftrifecta classify-move-status-normalisation
  hive-knowledge.kanban.domain/classify-move
  {:golden-path "test/golden/kanban/classify-move-status-normalisation.edn"
   :apply?      true
   :xf          summarise
   :cases       {:string-todo      ["t1" "todo" regular]
                 :keyword-todo     ["t1" :todo regular]
                 :qualified-todo   ["t1" :task/todo regular]
                 :keyword-review   ["t1" :review regular]
                 :keyword-done     ["t1" :done regular]
                 :keyword-doing-ep ["t1" :doing epic]
                 :keyword-unknown  ["t1" :bogus regular]
                 :nil              ["t1" nil regular]
                 :blank            ["t1" "   " regular]
                 :empty            ["t1" "" regular]}
   :gen         (gen/tuple (gen/return "t1")
                           gen-status
                           (gen/elements [regular epic]))
   :pred        domain/move-effect?
   :num-tests   200
   :mutations   [["str-of-keyword" pre-fix-classify]
                 ["keyword-as-none"
                  (fn [task-id new-status _]
                    (if (string? new-status)
                      (domain/move-effect :move/standard {:task-id task-id :new-status :task/todo})
                      (domain/move-effect :move/none)))]
                 ["always-none" (fn [_ _ _] (domain/move-effect :move/none))]]})
