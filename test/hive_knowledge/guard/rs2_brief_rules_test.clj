;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.rs2-brief-rules-test
  "The RS2 draft guard rules, audited in the engine before any of them is made
   live: brief and hand-off file writes, card-less spawns, spawn text that
   points at an md brief (8 rules), and G1, writes into an ad hoc .artifacts/
   folder (3 rules), whose reasons now name `memory artifact register`; and
   the NIH block (CQ-7, CQ-8: 7 rules), which warns when an edit adds a
   private copy of a helper a released library already has.

   Both blocks are DISABLED drafts. Each fixture is wrapped in the live fence
   here, inside the test, and read through the parser the memory source uses,
   so what passes here is exactly what would load. The example audit runs on
   enabled copies: a disabled rule is never a candidate, so it cannot fire."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-guard.core.examples :as gx]
            [hive-knowledge.guard.memory-source :as ms]
            [hive-spi.guard.rule :as rule]))

(def ^:private fence (str/join (repeat 3 "`")))

(defn- fixture-rules
  "The rule block in `resource`, wrapped in the live fence and parsed as the
   memory source parses an entry."
  [resource id]
  (ms/parse-rules
   {:id      id
    :content (str "# draft\n\n" fence "guard-rule\n"
                  (slurp (io/resource resource))
                  "\n" fence "\n")}))

(defn- brief-rules []
  (fixture-rules "hive_knowledge/guard/rs2_brief_rules.edn" "20261206145710-1b0cd8ed"))

(defn- artifacts-rules []
  (fixture-rules "hive_knowledge/guard/rs2_artifacts_rules.edn" "20261130113631-7e110162"))

(defn- nih-rules []
  (fixture-rules "hive_knowledge/guard/cq7_nih_rules.edn" "20261206185321-16a3f19f"))

(defn- enabled [rules] (mapv #(assoc % :rule/enabled? true) rules))

(defn- failures-of [report]
  (pr-str (remove #(= :ok (:status %)) (:results report))))

(defn- block-holds
  [rules n]
  (testing "rule count"
    (is (= n (count rules))))
  (testing "every rule conforms to GuardRule"
    (is (every? rule/valid? rules) (pr-str (keep rule/explain rules))))
  (testing "every verdict is :warn"
    (is (every? #(= :warn (:rule/verdict %)) rules)))
  (testing "every rule is written disabled"
    (is (every? #(false? (:rule/enabled? %)) rules)))
  (testing "no triple backtick in any reason"
    (is (not-any? #(str/includes? (:rule/reason %) fence) rules)))
  (testing "a disabled rule is never a candidate, not even for its own :fires"
    (is (not-any? (fn [r]
                    (some #(rule/candidate? r (gx/example->event r %))
                          (get-in r [:rule/examples :fires])))
                  rules)))
  (testing "the enabled copies hold their own examples"
    (let [report (gx/audit (enabled rules))]
      (is (= [] (:failed report)) (failures-of report))
      (is (= [] (:unexampled report)))
      (is (= n (:ok report))))))

(deftest the-brief-block-parses-and-holds-its-own-examples
  (block-holds (brief-rules) 8))

(deftest the-artifacts-block-parses-and-holds-its-own-examples
  (block-holds (artifacts-rules) 3))

(deftest everyday-calls-under-the-home-directory
  (let [home  (fn [rel] (str (System/getProperty "user.home") rel))
        fired (fn [example]
                (into [] (keep #(when (gx/fires? % (gx/example->event % example)) (:rule/id %)))
                      (enabled (brief-rules))))]
    (testing "the absolute spelling of the fixture's ~ paths judges the same"
      (is (= [:guard/rs2-no-brief-file-native-write]
             (fired {:tool/name "Write"
                     :tool/input {:file_path (home "/.claude/jobs/abcd1234/tmp/review-brief.md")
                                  :content "x"}})))
      (is (= [] (fired {:tool/name "Write"
                        :tool/input {:file_path (home "/PP/hive/hive-mcp/resources/presets/reviewer.md")
                                     :content "x"}})))
      (is (= [] (fired {:tool/name "Write"
                        :tool/input {:file_path (home "/PP/hive/hive-mcp/docs/RESUME.md")
                                     :content "x"}}))))))

(deftest the-artifacts-reasons-name-the-register-verb
  (doseq [r (artifacts-rules)]
    (is (str/includes? (:rule/reason r)
                       "`memory artifact register path=<file> lane=<lane> kind=<kind> card=<card id>`")
        (str (:rule/id r)))
    (is (not (str/includes? (:rule/reason r) "type=artifact")) (str (:rule/id r)))))

(deftest the-nih-block-parses-and-holds-its-own-examples
  (block-holds (nih-rules) 7))

(defn- index-of [s sub] (str/index-of s sub))

(deftest the-nih-reasons-name-the-shared-function-and-its-require
  (let [by-id (into {} (map (juxt :rule/id identity)) (nih-rules))
        resolver (:rule/reason (by-id :guard/cq7-nih-private-resolver))
        clock    (:rule/reason (by-id :guard/cq7-nih-private-clock))]
    (testing "the resolver rule names hive-dsl.resolve/try-resolve first, hive-spi soft-resolve only for absent vs broken"
      (is (str/includes? resolver "hive-dsl.resolve/try-resolve (hive-dsl 0.8.0)"))
      (is (str/includes? resolver "(:require [hive-dsl.resolve :refer [try-resolve]])"))
      (is (str/includes? resolver "the var or nil"))
      (is (str/includes? resolver "hive-spi.resolve/soft-resolve"))
      (is (str/includes? resolver "(:require [hive-spi.resolve :as resolve])"))
      (is (str/includes? resolver "answers a Result"))
      (is (< (index-of resolver "hive-dsl.resolve/try-resolve")
             (index-of resolver "hive-spi.resolve/soft-resolve"))))
    (testing "the clock rule names now-millis and iso-timestamp, its require and the injectable clock"
      (is (str/includes? clock "hive-spi.time.ports"))
      (is (str/includes? clock "(time/now-millis)"))
      (is (str/includes? clock "(time/iso-timestamp)"))
      (is (str/includes? clock "(:require [hive-spi.time.ports :as time])"))
      (is (str/includes? clock "active clock")))))

(deftest the-nih-rules-judge-only-the-added-text
  (let [fired (fn [example]
                (into [] (keep #(when (gx/fires? % (gx/example->event % example)) (:rule/id %)))
                      (enabled (nih-rules))))]
    (testing "the idiom in the text an Edit removes is not judged"
      (is (= [] (fired {:tool/name "Edit"
                        :tool/input {:file_path "/srv/ws/hive-git/src/hive_git/addon.clj"
                                     :old_string "(defn- now-ms [] (System/currentTimeMillis))"
                                     :new_string "(time/now-millis)"}}))))
    (testing "a worktree of hive-spi is inside hive-spi"
      (is (= [] (fired {:tool/name "Write"
                        :tool/input {:file_path "/srv/ws/.worktrees/hive-spi-feat-clock/src/hive_spi/time/x.clj"
                                     :content "(defn now-ms [] (System/currentTimeMillis))"}}))))
    (testing "a large edit is judged without a fault: no regex recursion per character"
      (let [body (apply str "(ns x)\n" (repeat 400 "(defn f [x] (let [y \"s \\\" q\"] (inc x)))\n"))
            idiom "(defn- r [s] (try (requiring-resolve s) (catch Throwable _ nil)))"
            path "/srv/ws/hive-mcp/src/hive_mcp/x.clj"]
        (is (= [] (fired {:tool/name "Write" :tool/input {:file_path path :content body}})))
        (is (= [:guard/cq7-nih-private-resolver]
               (fired {:tool/name "Write" :tool/input {:file_path path :content (str body idiom)}})))
        (is (= [] (fired {:tool/name "MultiEdit"
                          :tool/input {:file_path path :edits [{:old_string idiom :new_string body}]}})))
        (is (= [:guard/cq7-nih-private-resolver]
               (fired {:tool/name "MultiEdit"
                       :tool/input {:file_path path :edits [{:old_string "a" :new_string "b"}
                                                            {:old_string "c" :new_string (str body idiom)}]}})))))
    (testing "a worktree of another repository is judged"
      (is (= [:guard/cq7-nih-private-clock]
             (fired {:tool/name "Write"
                     :tool/input {:file_path "/srv/ws/.worktrees/hive-mcp-feat-x/src/hive_mcp/x.clj"
                                  :content "(defn now-ms [] (System/currentTimeMillis))"}}))))))

(deftest the-released-home-reasons-name-the-library-function-and-its-require
  (let [by-id (into {} (map (juxt :rule/id :rule/reason)) (nih-rules))
        says  (fn [id & parts]
                (doseq [p parts]
                  (is (str/includes? (by-id id) p) (str id " names " p))))]
    (says :guard/cq8-nih-private-mcp-content
          "hive-spi.mcp.content (hive-spi 1.5.1)" "(:require [hive-spi.mcp.content :as content])"
          "(content/text-result data)" "(content/error-result msg detail)" "{:is-error? true}")
    (says :guard/cq8-nih-private-expand-tilde
          "hive-system.path/expand-tilde" "(:require [hive-system.path :as path])"
          "20261206185436-671f4b26" "card 20261206175447-3ea1f221" "hive-knowledge/src/hive_knowledge/guard")
    (says :guard/cq8-nih-private-read-edn
          "hive-di.file/read-edn (hive-di 0.5.3)" "(:require [hive-di.file :as di-file])" "(err :io/edn-read")
    (says :guard/cq8-nih-private-backoff
          "hive-dsl.result.agentop/backoff-delay-ms (hive-dsl 0.8.0)"
          "(:require [hive-dsl.result.agentop :as agentop])" ":first-attempt")
    (says :guard/cq8-nih-private-git-fixture
          "hive-test.fixtures (hive-test 0.6.1)" "(:require [hive-test.fixtures :as fx])"
          "Only files under test/ are judged")))

(deftest every-nih-rule-judges-a-17-kB-write-and-multi-edit-without-a-fault
  (let [fired (fn [example]
                (into [] (keep #(when (gx/fires? % (gx/example->event % example)) (:rule/id %)))
                      (enabled (nih-rules))))
        body  (apply str "(ns x)\n" (repeat 400 "(defn f [x] (let [y \"s \\\" q\"] (inc x)))\n"))
        src   "/srv/ws/hive-cloak/src/hive_cloak/x.clj"
        cases [[:guard/cq7-nih-private-resolver src "(defn- r [s] (try (requiring-resolve s) (catch Throwable _ nil)))"]
               [:guard/cq7-nih-private-clock src "(defn- now-ms [] (System/currentTimeMillis))"]
               [:guard/cq8-nih-private-mcp-content src "(defn- text-result [d] {:type \"text\" :text (to-json d)})"]
               [:guard/cq8-nih-private-expand-tilde src "(defn expand-home [p] (str/replace p #\"^~\" home))"]
               [:guard/cq8-nih-private-read-edn src "(defn- read-edn [p] (with-open [r (java.io.PushbackReader. (io/reader p))] (edn/read r)))"]
               [:guard/cq8-nih-private-backoff src "(defn- backoff-ms [n] (* 100 (bit-shift-left 1 n)))"]
               [:guard/cq8-nih-private-git-fixture "/srv/ws/hive-cloak/test/hive_cloak/x_test.clj"
                "(defn- git! [dir & args] (apply sh dir \"git\" \"-c\" \"user.email=t@t\" args))"]]]
    (is (< 16000 (count body)))
    (testing "the large body alone warns nothing, in src and in test"
      (is (= [] (fired {:tool/name "Write" :tool/input {:file_path src :content body}})))
      (is (= [] (fired {:tool/name "MultiEdit"
                        :tool/input {:file_path "/srv/ws/hive-cloak/test/hive_cloak/x_test.clj"
                                     :edits [{:old_string "a" :new_string body}]}}))))
    (doseq [[id path idiom] cases]
      (testing (str id " finds its copy at the end of a large Write and MultiEdit")
        (is (= [id] (fired {:tool/name "Write" :tool/input {:file_path path :content (str body idiom "\n")}})))
        (is (= [id] (fired {:tool/name "MultiEdit"
                            :tool/input {:file_path path
                                         :edits [{:old_string "a" :new_string "b"}
                                                 {:old_string "c" :new_string (str body idiom "\n")}]}})))))))
