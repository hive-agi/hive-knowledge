(ns hive-knowledge.kanban.history-test
  "move-to-done-with-history! writes through the hive-spi kanban port and
   answers an error when the write did not land (kanban
   [HK-HISTORY-DEAD-FACADE])."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-knowledge.kanban.history :as history]
            [hive-spi.kanban :as kanban]
            [hive-spi.kanban.registry :as registry]))

(defn- saved-providers []
  (into {} (for [port [:IKanbanRead :IKanbanWrite]
                 :when (registry/registered? port)]
             [port (registry/provider port)])))

(defn- with-clean-registry [f]
  (let [saved (saved-providers)]
    (registry/reset-providers!)
    (try (f)
         (finally
           (registry/reset-providers!)
           (doseq [[port impl] saved] (registry/register! port impl))))))

(use-fixtures :each with-clean-registry)

(defn- board-provider
  "An in-memory board behind both kanban ports. `board` is an atom of
   id -> Task; transition! moves a known task and refuses an unknown one."
  [board]
  (reify
    kanban/IKanbanRead
    (list-tasks [_ _] (vec (vals @board)))
    (get-task [_ id] (get @board id))
    kanban/IKanbanWrite
    (transition! [_ {:keys [task-id new-status]}]
      (if (contains? @board task-id)
        {:ok (get (swap! board assoc-in [task-id :status] new-status) task-id)}
        {:err {:error :kanban/invalid-task :message (str "no task " task-id)}}))
    (create-task! [_ _] {:err {:error :kanban/unsupported}})))

(def ^:private entry
  {:id      "t-1"
   :content {:title "ship the fix" :priority "high" :status "inreview"}
   :tags    ["kanban" "inreview" "priority-high"]})

(defn- payload [response] (json/read-str (:text response) :key-fn keyword))

(deftest done-move-is-written-and-read-back
  (let [board (atom {"t-1" {:id "t-1" :title "ship the fix" :status "inreview" :priority "high"}})
        impl  (board-provider board)]
    (registry/register! :IKanbanRead impl)
    (registry/register! :IKanbanWrite impl)
    (let [response (history/move-to-done-with-history! entry "t-1" "/tmp/project")]
      (testing "the board holds the move"
        (is (= "done" (:status (registry/get-task "t-1")))))
      (testing "the answer is a success slim of the moved task"
        (is (not (:isError response)))
        (is (= {:id "t-1" :title "ship the fix" :status "done" :priority "high"}
               (payload response)))))))

(deftest no-provider-answers-an-error
  (testing "with no IKanbanWrite provider nothing is written and the answer says so"
    (let [response (history/move-to-done-with-history! entry "t-1" nil)]
      (is (true? (:isError response)))
      (is (= "text" (:type response)))
      (is (re-find #"provider-unavailable" (:text response))))))

(deftest refused-write-answers-an-error
  (let [impl (board-provider (atom {}))]
    (registry/register! :IKanbanWrite impl)
    (let [response (history/move-to-done-with-history! entry "t-1" nil)]
      (is (true? (:isError response)))
      (is (re-find #"invalid-task" (:text response))))))

(deftest blank-task-id-answers-an-error
  (let [response (history/move-to-done-with-history! entry nil nil)]
    (is (true? (:isError response)))))
