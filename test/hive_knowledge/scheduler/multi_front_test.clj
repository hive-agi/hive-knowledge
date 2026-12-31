(ns hive-knowledge.scheduler.multi-front-test
  "Front detection and prompt building: the two pure fns of the multi-front
   coordinator. The spawn lifecycle (start/stop/status, event listener) has no
   injectable seam — it resolves hive-mcp fns through requiring-resolve — so it
   is exempted in contract_coverage_12_test, not tested here."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.string :as str]
            [hive-knowledge.scheduler.multi-front :as mf]
            [hive-test.trifecta :refer [deftrifecta]]))

;; ---------------------------------------------------------------------------
;; detect-fronts
;; ---------------------------------------------------------------------------

(deftrifecta detect-fronts-rules
  hive-knowledge.scheduler.multi-front/detect-fronts
  {:golden-path "test/golden/scheduler/detect-fronts.edn"
   :cases {:empty          []
           :parallel-fixes [{:id "1" :title "fix a" :status :todo}
                            {:id "2" :title "fix b" :status :todo}]
           :numbered-k8s   [{:id "1" :title "k8s-2: b" :status :todo}
                            {:id "2" :title "k8s-1: a" :status :todo}]}
   :xf   (fn [fronts]
           (mapv (fn [f]
                   (-> f
                       (update :tasks (fn [ts] (mapv (fn [t] (select-keys t [:id :title :status])) ts)))))
                 fronts))
   :gen  (gen/vector
          (gen/hash-map :id gen/string-alphanumeric
                        :title (gen/fmap (fn [[p s]] (str p s))
                                         (gen/tuple (gen/elements ["k8s" "fix" "cljel" "port " "zzz"])
                                                    gen/string-alphanumeric))
                        :status (gen/elements [:todo :done]))
          0 5)
   :pred (fn [fronts]
           (and (vector? fronts)
                (every? (fn [f] (and (keyword? (:front-id f))
                                     (integer? (:size f))
                                     (not (neg? (:size f)))
                                     (boolean? (:parallel? f))))
                        fronts)
                ;; sorted by size descending
                (apply >= (concat (map :size fronts) [0]))))
   :num-tests 100
   :mutations [["constant-misc" (fn [_] [{:front-id :misc :tasks [] :size 0 :parallel? true :task-ids []}])]
               ["unsorted"       (fn [tasks] (vec (reverse (mf/detect-fronts tasks))))]]})

(defspec every-task-lands-in-exactly-one-front 100
  (prop/for-all [ts (gen/vector
                     (gen/hash-map :id gen/string-alphanumeric
                                   :title (gen/fmap (fn [[p s]] (str p s))
                                                    (gen/tuple (gen/elements ["k8s" "fix" "port " "q"])
                                                               gen/string-alphanumeric))
                                   :status (gen/return :todo))
                     0 6)]
    (let [fronts (mf/detect-fronts ts)]
      (= (count ts) (reduce + (map :size fronts))))))

;; ---------------------------------------------------------------------------
;; build-front-prompt
;; ---------------------------------------------------------------------------

(deftrifecta build-front-prompt-shape
  hive-knowledge.scheduler.multi-front/build-front-prompt
  {:golden-path "test/golden/scheduler/build-front-prompt.edn"
   :cases {:parallel   {:front-id :bugfix
                        :tasks [{:id "1" :title "fix a" :status :todo}]
                        :size 1 :parallel? true :task-ids ["1"]}
           :sequential {:front-id :k8s
                        :tasks [{:id "1" :title "k8s-1: a" :status :todo}]
                        :size 1 :parallel? false :task-ids ["1"]}}
   :xf   (fn [s] (cond
                   (str/includes? s "**independent**") :parallel-prompt
                   (str/includes? s "**sequential**")  :sequential-prompt
                   :else                               :other))
   :gen  (gen/hash-map
          :front-id (gen/elements [:bugfix :k8s :misc])
          :tasks (gen/vector
                  (gen/hash-map :id gen/string-alphanumeric
                                :title gen/string-alphanumeric
                                :status (gen/return :todo))
                  1 3)
          :size (gen/choose 1 3)
          :parallel? gen/boolean
          :task-ids (gen/vector gen/string-alphanumeric 0 3))
   :pred (fn [s] (and (string? s) (str/includes? s "# Front:")))
   :num-tests 100
   :mutations [["blank-prompt" (fn [_] "")]
               ["no-workflow" (fn [front] (str "# Front: " (name (:front-id front))))]]})

(deftest prompt-carries-every-task-and-the-completion-ritual
  (let [s (mf/build-front-prompt {:front-id :bugfix
                                  :tasks [{:id "t1" :title "fix a" :status :todo}
                                          {:id "t2" :title "fix b" :status :todo
                                           :description "details here"}]
                                  :size 2 :parallel? true :task-ids ["t1" "t2"]}
                                 :cwd "/tmp/wt")]
    (is (str/includes? s "fix a"))
    (is (str/includes? s "(kanban: t1)"))
    (is (str/includes? s "details here"))
    (is (str/includes? s "session complete"))
    (is (str/includes? s "Working directory: /tmp/wt"))
    (is (str/includes? s "Do NOT spawn other lings"))))
