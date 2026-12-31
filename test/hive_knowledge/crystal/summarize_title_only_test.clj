(ns hive-knowledge.crystal.summarize-title-only-test
  "A completed task harvested from DataScript has :title and no :content. The
   mechanical session summary must keep it (kanban 20260901163920-1c0f7cf1)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-knowledge.crystal.summarize :as summarize]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private cases
  {:title-only     [{:id "t1" :title "Fix auth bug"} {:id "t2" :title "Add validation"}]
   :content-only   [{:content "## Completed: x"}]
   :blank-both     [{:content "  " :title ""} {:content nil :title nil}]
   :mixed          [{:title "A"} {:content "B"} {:other 1} "not-a-map"]
   :empty          []
   :nil-input      nil})

(def ^:private gen-notes
  (gen/vector (gen/map (gen/elements [:title :content :id])
                       (gen/one-of [gen/string-alphanumeric (gen/return "") (gen/return nil)])
                       {:max-elements 3})
              0 5))

(deftrifecta summarizable-notes-contract
  hive-knowledge.crystal.summarize/summarizable-notes
  {:golden-path "test/golden/crystal/summarizable-notes.edn"
   :cases       cases
   :gen         gen-notes
   :mutations   [["content-only-filter"
                  (fn [notes]
                    (->> (or notes []) (filter map?)
                         (filterv #(let [c (:content %)]
                                     (and (some? c)
                                          (if (string? c) (not (str/blank? c)) true))))))]
                 ["keeps-blank"
                  (fn [notes] (filterv map? (or notes [])))]]})

(deftest tasks-only-harvest-is-summarized
  (testing "title-only tasks produce a summary that names them, not nil"
    (let [tasks  [{:id "task-1" :title "Fix auth bug" :source :datascript}
                  {:id "task-2" :title "Add validation" :source :datascript}]
          result (summarize/mechanical-session-summary tasks [])]
      (is (some? result))
      (is (str/includes? (:content result) "- Fix auth bug"))
      (is (str/includes? (:content result) "- Add validation"))))
  (testing "a blank :content falls back to the :title, never an empty line"
    (is (= ["- Fix auth bug"]
           (summarize/note-summary-lines [{:content "  " :title "Fix auth bug"}]))))
  (testing "nothing to summarize still answers nil"
    (is (nil? (summarize/mechanical-session-summary [{:title " "}] [])))))
