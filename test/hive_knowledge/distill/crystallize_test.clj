;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.distill.crystallize-test
  "Pure core of the distill stage: views, prompt, strict answer parsing,
   entry shape, candidate selection, cap arithmetic. No stubs, no IO."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.distill.crystallize :as sut]
            [hive-knowledge.distill.schema :as ds]
            [malli.core :as m]))

(def synth-entity
  {:kg-synthetic/id "synth-1"
   :kg-synthetic/type :semantic-cluster
   :kg-synthetic/label "semantic-cluster cluster (3 members)"
   :kg-synthetic/scope "hive"
   :kg-synthetic/members #{"e-3" "e-1" "e-2"}
   :kg-synthetic/confidence 0.7})

(def view (sut/synthetic->view synth-entity))

(def members
  (mapv sut/entry->member
        [{:id "e-1" :type "decision" :tags ["kg"] :content "Promotion scan exceeds the 15 s budget."}
         {:id "e-2" :type :note :tags [:kg] :content {:edn "map"}}
         {:id "e-3" :type nil :tags nil :content nil}]))

;; --- views --------------------------------------------------------------------

(deftest synthetic->view-reads-entity
  (is (= {:id "synth-1" :type :semantic-cluster
          :label "semantic-cluster cluster (3 members)" :scope "hive"
          :members ["e-1" "e-2" "e-3"] :confidence 0.7 :distill-status nil}
         view))
  (is (m/validate ds/SyntheticView view))
  (testing "a recorded status is read back"
    (is (= :refused (:distill-status
                     (sut/synthetic->view (assoc synth-entity :kg-synthetic/distill-status :refused)))))))

(deftest entry->member-normalises
  (is (= {:id "e-1" :type "decision" :tags ["kg"] :text "Promotion scan exceeds the 15 s budget."}
         (first members)))
  (is (= "{:edn \"map\"}" (:text (second members))))
  (is (= {:id "e-3" :type nil :tags [] :text ""} (nth members 2)))
  (testing "long content is cut"
    (let [m (sut/entry->member {:id "x" :content (apply str (repeat 2000 "a"))})]
      (is (<= (count (:text m)) (+ sut/max-member-chars 2))))))

;; --- prompt -------------------------------------------------------------------

(deftest build-messages-shape
  (let [[sys user :as msgs] (sut/build-messages view members)]
    (is (= ["system" "user"] (map :role msgs)))
    (is (m/validate [:vector ds/Message] msgs))
    (is (str/includes? (:content sys) "EDN map"))
    (is (str/includes? (:content sys) "Never write an axiom"))
    (doseq [s ["synth-1" "e-1" "e-2" "e-3" "3 members" "scope hive" "(no content)" "15 s budget"]]
      (is (str/includes? (:content user) s) s))))

(deftest build-messages-deterministic
  (is (= (sut/build-messages view members) (sut/build-messages view members))))

;; --- parse-answer -------------------------------------------------------------

(deftest parse-create
  (is (= {:action :create :type :principle :title "Promote at reinforcement" :content "Scan never fits (e-1)."}
         (sut/parse-answer "{:action :create :type :principle :title \" Promote at reinforcement \" :content \"Scan never fits (e-1).\"}")))
  (is (= :learning (:type (sut/parse-answer "{:action :create :type :learning :title \"t\" :content \"c\"}")))))

(deftest parse-refuse
  (is (= {:action :refuse :cause :model :reason "No shared claim."}
         (sut/parse-answer "{:action :refuse :reason \"No shared claim.\"}"))))

(deftest parse-tolerates-one-fence-only
  (is (= :create (:action (sut/parse-answer "```edn\n{:action :create :type :learning :title \"t\" :content \"c\"}\n```"))))
  (is (= :malformed (:cause (sut/parse-answer "Here you go:\n{:action :refuse :reason \"x\"}")))))

(deftest parse-malformed-is-refusal-with-reason
  (doseq [[text why] [[nil "empty"]
                      ["   " "empty"]
                      ["{:action :create" "unreadable"]
                      ["{:action :refuse :reason \"a\"} {:x 1}" "more than one form"]
                      ["[:create]" "expected a map"]
                      ["{:action :maybe}" ":action must be"]
                      ["{:action :create :type :axiom :title \"t\" :content \"c\"}" ":type must be"]
                      ["{:action :create :type :principle :content \"c\"}" ":title missing"]
                      ["{:action :create :type :principle :title \"t\" :content \"  \"}" ":content missing"]
                      [(str "{:action :create :type :principle :title \"" (apply str (repeat 200 "t")) "\" :content \"c\"}") ":title longer"]
                      ["{:action :refuse}" "without a :reason"]
                      ["{:action :create :type #=(eval 1)}" "unreadable"]]]
    (let [a (sut/parse-answer text)]
      (is (= :refuse (:action a)) (pr-str text))
      (is (= :malformed (:cause a)) (pr-str text))
      (is (str/includes? (:reason a) why) (pr-str [text (:reason a)]))
      (is (m/validate ds/CrystallizerAnswer a)))))

;; --- entry shape --------------------------------------------------------------

(deftest entry-draft-shape
  (let [d (sut/entry-draft view {:action :create :type :principle :title "T" :content "C"} {})]
    (is (m/validate ds/EntryDraft d))
    (is (= "principle" (:type d)))
    (is (= "short" (:duration d)))
    (is (= ["emerged" "emerged-pending" "synthetic:synth-1" "scope:project:hive"] (:tags d)))
    (is (= ["e-1" "e-2" "e-3"] (:derived-from d)))
    (is (str/starts-with? (:content d) "T\n\nC"))
    (is (str/includes? (:content d) "synth-1")))
  (testing "configured duration, scope already a tag, no scope"
    (is (= "medium" (:duration (sut/entry-draft view {:action :create :type :learning :title "T" :content "C"}
                                                {:entry-duration "medium"}))))
    (is (= "scope:project:x" (sut/scope-tag "scope:project:x")))
    (is (nil? (sut/scope-tag nil)))
    (is (= 3 (count (:tags (sut/entry-draft (assoc view :scope nil)
                                            {:action :create :type :learning :title "T" :content "C"} nil)))))))

;; --- selection ----------------------------------------------------------------

(defn- v [id n & {:as more}]
  (merge {:id id :type :semantic-cluster :label nil :scope "hive"
          :members (mapv #(str id "-m" %) (range n)) :confidence 0.5 :distill-status nil}
         more))

(deftest eligible-rules
  (is (true? (sut/eligible? (v "a" 2) nil)))
  (is (false? (sut/eligible? (v "a" 1) nil)))
  (is (false? (sut/eligible? (v "a" 16) nil)))
  (is (true? (sut/eligible? (v "a" 16) {:max-members 20})))
  (is (false? (sut/eligible? (v "a" 3 :distill-status :created) nil)))
  (is (false? (sut/eligible? (v "a" 3 :distill-status :refused) nil))))

(deftest select-candidates-orders-filters-and-caps
  (let [views [(v "c" 3 :confidence 0.4) (v "a" 3 :confidence 0.9) (v "b" 3 :confidence 0.9)
               (v "d" 3 :distill-status :refused) (v "e" 40) (v "f" 3 :confidence nil)]]
    (is (= ["a" "b" "c" "f"] (mapv :id (sut/select-candidates views nil nil))))
    (is (= ["a" "c" "f"] (mapv :id (sut/select-candidates views ["b"] nil))))
    (is (= ["a" "b"] (mapv :id (sut/select-candidates views [] {:limit 2}))))
    (is (= [] (sut/select-candidates views nil {:limit 0})))
    (is (= 25 (count (sut/select-candidates (mapv #(v (str "s" %) 3) (range 30)) nil nil))))))

;; --- caps ---------------------------------------------------------------------

(def day-ms (* 24 60 60 1000))

(deftest ledger-rolls-by-utc-day
  (is (= {:day 2 :count 0} (sut/ledger-today nil (* 2 day-ms))))
  (is (= {:day 2 :count 7} (sut/ledger-today {:day 2 :count 7} (+ 5 (* 2 day-ms)))))
  (is (= {:day 3 :count 0} (sut/ledger-today {:day 2 :count 7} (* 3 day-ms))))
  (is (= {:day 3 :count 2} (sut/ledger-spend {:day 2 :count 7} (* 3 day-ms) 2))))

(deftest allowance-is-min-of-both-caps
  (let [now (* 10 day-ms) caps {:per-wrap-cap 5 :per-day-cap 50}]
    (is (= 5 (sut/allowance nil now 0 caps)))
    (is (= 2 (sut/allowance nil now 3 caps)))
    (is (= 0 (sut/allowance nil now 9 caps)) "never negative")
    (is (= 1 (sut/allowance {:day 10 :count 49} now 0 caps)))
    (is (= 0 (sut/allowance {:day 10 :count 50} now 0 caps)))
    (is (= 5 (sut/allowance {:day 9 :count 50} now 0 caps)) "yesterday's spend is forgotten")
    (is (= 5 (sut/allowance nil now 0 nil)) "defaults 5 / 50")))
