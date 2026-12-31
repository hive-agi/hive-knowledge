(ns hive-knowledge.crystal.prompt-format-test
  "Regression tests for synthesis prompt formatting.

   Bug 20260428091106-06a2089d: hivemind shouts harvested via
   `hive-mcp.channel.piggyback/fetch-history` use the abbreviated
   `{:a :e :m :t}` shape, but the original `format-shout` destructured
   `{:agent-id :event-type :message}`. Every shout fed to the LLM
   synthesis prompt rendered as `- [] () `, which the LLM reported back
   as 'empty hivemind shouts ([] ())' during a high-throughput bulk
   kanban hygiene pass (69 review→done in ~8 min, 11 empty shouts).

   Both shapes must format correctly; truly empty shouts must be
   suppressed so they do not pollute the prompt."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [hive-knowledge.crystal.prompt-format :as pfmt]))

;; =============================================================================
;; Regression: bug 20260428091106-06a2089d
;; =============================================================================

(deftest format-shout-handles-abbreviated-piggyback-shape
  (testing "abbreviated {:a :e :m :t} shape (from piggyback/fetch-history) renders correctly"
    (is (= "- [ling-A] (completed) Task done!"
           (pfmt/format-shout {:a "ling-A" :e "completed" :m "Task done!" :t "fix-bug"}))
        "Abbreviated shape must be destructured, not produce empty `[] ()`"))

  (testing "full {:agent-id :event-type :message :task} shape (from hivemind/shout!) renders correctly"
    (is (= "- [ling-B] (progress) Working hard"
           (pfmt/format-shout {:agent-id "ling-B"
                               :event-type :progress
                               :message "Working hard"
                               :task "feature-X"}))
        "Full shape must continue to work after the abbreviated-key fix"))

  (testing "abbreviated shape with keyword event-type"
    (is (= "- [ling-C] (started) Beginning"
           (pfmt/format-shout {:a "ling-C" :e :started :m "Beginning"}))
        "Keyword event-types must be name'd whether full or abbreviated"))

  (testing "task fallback when message is blank"
    (is (= "- [ling-D] (completed) my-task"
           (pfmt/format-shout {:a "ling-D" :e "completed" :m "" :t "my-task"}))
        "Blank :m must fall back to :t for body")))

(deftest format-shout-never-renders-empty-bracket-paren
  (testing "format-shout never produces the literal `[] ()` signature"
    (let [outputs [(pfmt/format-shout {})
                   (pfmt/format-shout {:a nil :e nil :m nil :t nil})
                   (pfmt/format-shout {:agent-id nil :event-type nil :message nil :task nil})
                   (pfmt/format-shout {:a "x" :e "y" :m nil :t nil})]]
      (doseq [out outputs]
        (is (not (str/includes? out "[] ()"))
            (str "Should not contain the bug-signature `[] ()`, got: " (pr-str out)))))))

(deftest format-shouts-suppresses-fully-empty-shouts
  (testing "format-shouts drops shouts with no identifying fields nor body"
    (let [empty-shouts [{:a nil :e nil :m nil :t nil}
                        {:agent-id nil :event-type nil :message nil}
                        {:a "" :e "" :m "" :t ""}]]
      (is (= "(no hivemind activity)" (pfmt/format-shouts empty-shouts))
          "All-empty shouts must be filtered → fallback rendered")))

  (testing "format-shouts keeps shouts with at least some identifying field"
    (let [mixed [{:a nil :e nil :m nil :t nil}     ;; drop
                 {:a "ling-X" :e "progress" :m ""} ;; keep (agent + event-type)
                 {:a nil :e nil :m "raw text"}]]   ;; keep (body)
      (let [output (pfmt/format-shouts mixed)]
        (is (str/includes? output "ling-X")
            "Shout with identifying agent must survive filtering")
        (is (str/includes? output "raw text")
            "Shout with body content must survive filtering")
        (is (= 2 (count (str/split-lines output)))
            "Exactly two shouts should remain (one filtered out)")))))

(deftest format-shouts-bulk-op-regression
  (testing "11 abbreviated shouts (the original bulk-op scenario) all render with content"
    (let [bulk-shouts (vec (for [i (range 11)]
                             {:a (str "ling-" i)
                              :e "completed"
                              :m (str "Task " i " done")
                              :t (str "task-" i)
                              :ts (System/currentTimeMillis)
                              :p "hive-mcp"}))
          output (pfmt/format-shouts bulk-shouts)]
      (is (not (str/includes? output "[] ()"))
          "Bulk-op output must not contain the empty-shout signature")
      (is (= 11 (count (str/split-lines output)))
          "All 11 shouts must render as distinct lines")
      (doseq [i (range 11)]
        (is (str/includes? output (str "ling-" i))
            (str "ling-" i " must appear in output"))
        (is (str/includes? output (str "Task " i " done"))
            (str "message body for ling-" i " must appear"))))))

;; =============================================================================
;; scope-shouts also normalised across both shapes
;; =============================================================================

(deftest scope-shouts-handles-both-shapes
  (testing "project-id filter works on abbreviated :p key"
    (let [shouts [{:a "x" :e "y" :m "in-scope"  :p "hive-mcp"}
                  {:a "y" :e "z" :m "off-scope" :p "other-proj"}]]
      (is (= 1 (count (pfmt/scope-shouts shouts "hive-mcp" nil)))
          "Abbreviated :p must filter just like full :project-id")))

  (testing "agent-id filter works on abbreviated :a key"
    (let [shouts [{:a "ling-coord" :e "y" :m "in-tree"}
                  {:a "ling-other" :e "z" :m "off-tree"}]]
      (is (= 1 (count (pfmt/scope-shouts shouts nil ["ling-coord"])))
          "Abbreviated :a must filter just like full :agent-id"))))
