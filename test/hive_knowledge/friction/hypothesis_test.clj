;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.friction.hypothesis-test
  "Hypothesis generation: grouping evidence per tool-cmd, reading an untrusted
   model reply into experiment-ready hypotheses, routing lab-ready vs kanban,
   and never asking twice about the same evidence. The model and the store
   are stubs handed in through their ports."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.set :as set]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [malli.core :as m]
            [hive-spi.memory.ports :as ports]
            [hive-knowledge.friction.core :as fc]
            [hive-knowledge.friction.hypothesis :as hyp]
            [hive-knowledge.friction.hypothesizer :as hz]
            [hive-knowledge.friction.store :as fs]))

(defn- report [tool cmd kind observed]
  {:tool tool :command cmd :kind kind :cost :detour :observed observed
   :origin :explicit :agent-id "a1"})

(defn- entry [id r] (assoc (fc/report->entry r) :id id))

(def code-a (entry "c1" (report "mcp__hive__code" "multi" :discoverability "Unknown command: multi")))
(def code-a2 (entry "c3" (report "mcp__hive__code" "multi" :unclear-error "error names no subdomain")))
(def code-b (entry "c2" (report "mcp__hive__code" "write-form" :param-shape "refuses without scope")))
(def mem-praise (entry "m1" (report "mcp__hive__memory" "search" :praise "fast and precise")))

;; =============================================================================
;; Grouping
;; =============================================================================

(deftest groups-per-tool-cmd-biggest-first
  (let [gs (hyp/group-evidence [code-a code-b code-a2] #{})]
    (is (= ["code/multi" "code/write-form"] (mapv :tool-cmd gs)))
    (is (= {:tool "code" :command "multi"} (select-keys (first gs) [:tool :command])))
    (is (= #{"c1" "c3"} (set (map :id (:entries (first gs))))))))

(deftest praise-alone-is-not-a-question
  (is (empty? (hyp/group-evidence [mem-praise] #{}))))

(deftest seen-evidence-is-not-asked-again
  (let [k (:key (first (hyp/group-evidence [code-a] #{})))]
    (is (empty? (hyp/group-evidence [code-a] #{k})))))

(deftest a-new-sighting-is-new-evidence
  (let [k1 (hyp/evidence-key [code-a])
        k2 (hyp/evidence-key [(update code-a :tags fc/merge-sighting
                                      (report "mcp__hive__code" "multi" :discoverability "Unknown command: multi"))])]
    (is (not= k1 k2))))

;; =============================================================================
;; Reading the model's reply
;; =============================================================================

(def good
  {:title "Unknown-command errors do not name the subdomain"
   :hypothesis "the dispatcher lists subdomains but not where the command lives"
   :proposed-change "when exactly one subdomain owns the command, name it in the error"
   :variant-kind :error-text
   :surface {:tool "code" :command "multi" :text-ref "error:unknown-command"}
   :variant-text "Unknown command 'multi'. Did you mean 'carto multi'?"
   :falsify {:metric :calls-to-first-success :direction :decrease
             :task-selector "tasks whose first call is code command=multi"}
   :experiment {:kind :lab :ref "error-text arms over tasks whose first call is code command=multi"}
   :confidence :high
   :evidence-ids ["c1"]})

(def code-change
  (assoc good :title "Route bare multi to carto multi" :variant-kind :code
         :variant-text nil :falsify {:metric :error-count :direction :decrease
                                     :task-selector "tasks calling code command=multi"}))

(deftest reads-a-fenced-edn-reply
  (is (= [good] (hyp/parse-reply (str "```edn\n" (pr-str [good]) "\n```") ["c1" "c2"]))))

(deftest coerces-string-enums-and-fills-the-surface
  (let [loose (-> good
                  (assoc :variant-kind "error-text" :confidence "high")
                  (assoc :falsify {:metric "calls-to-first-success" :direction ":decrease"
                                   :task-selector "tasks whose first call is code command=multi"})
                  (dissoc :surface))]
    (is (= [(assoc good :surface {:tool "code" :command "multi"})]
           (hyp/parse-reply (pr-str [loose]) ["c1"] {:tool "code" :command "multi"})))))

(deftest drops-hallucinated-evidence-and-invalid-maps
  (is (= [] (hyp/parse-reply (pr-str [(assoc good :evidence-ids ["zzz"])]) ["c1"]))
      "a hypothesis citing only unknown ids cites nothing, so it is invalid")
  (is (= [] (hyp/parse-reply (pr-str [(dissoc good :falsify)]) ["c1"]))
      "unfalsifiable hypotheses are dropped"))

(deftest prose-falsify-lines-are-rejected
  (testing "a bare string is not operational"
    (is (= [] (hyp/parse-reply (pr-str [(assoc good :falsify "if users still report confusion")]) ["c1"]))))
  (testing "a sentiment smuggled into the task selector is rejected"
    (is (= [] (hyp/parse-reply (pr-str [(assoc-in good [:falsify :task-selector]
                                                   "if users still report confusion")]) ["c1"]))))
  (testing "an unknown metric is rejected"
    (is (= [] (hyp/parse-reply (pr-str [(assoc-in good [:falsify :metric] :vibes)]) ["c1"])))))

(deftest text-kinds-need-the-exact-variant-text
  (is (= [] (hyp/parse-reply (pr-str [(dissoc good :variant-text)]) ["c1"])))
  (is (= 1 (count (hyp/parse-reply (pr-str [code-change]) ["c1"])))
      ":code needs no variant text"))

(deftest caps-the-count
  (is (= hyp/max-hypotheses-per-group
         (count (hyp/parse-reply (pr-str (repeat 9 good)) ["c1"])))))

(deftest a-hypothesis-names-the-experiment-that-tests-it
  (testing "no experiment, no hypothesis"
    (is (= [] (hyp/parse-reply (pr-str [(dissoc good :experiment)]) ["c1"]))))
  (testing "the experiment is a KPI verb, a replay cluster or a lab design"
    (is (= [] (hyp/parse-reply (pr-str [(assoc good :experiment {:kind :vibes :ref "ask around"})]) ["c1"])))
    (is (= [(assoc good :experiment {:kind :replay :ref "cluster code/multi-unknown-command"})]
           (hyp/parse-reply (pr-str [(assoc good :experiment {:kind "replay" :ref "cluster code/multi-unknown-command"})])
                            ["c1"]))
        "a string kind is coerced"))
  (testing "the parked entry names the prediction and the experiment"
    (let [e (hyp/hypothesis->entry good {:tool "code" :command "multi" :tool-cmd "code/multi"
                                         :key "abc123abc123" :entries [code-a]})]
      (is (some #{"hyp-experiment:lab"} (:tags e)))
      (is (re-find #"(?m)^Prediction: calls-to-first-success should decrease on " (:content e)))
      (is (re-find #"(?m)^Experiment: lab: error-text arms" (:content e))))))

(deftest read-reply-names-why-an-answer-yields-nothing
  (testing "an empty answer"
    (is (= :empty-answer (get-in (hyp/read-reply "  " ["c1"]) [:failure :reason])))
    (is (= :empty-answer (get-in (hyp/read-reply nil ["c1"]) [:failure :reason]))))
  (testing "prose (a refusal) is unparseable, and the failure quotes it"
    (let [f (:failure (hyp/read-reply "I can't help with that." ["c1"]))]
      (is (= :unparseable (:reason f)))
      (is (re-find #"I can't help with that" (:message f)))))
  (testing "maps that are not hypotheses"
    (let [f (:failure (hyp/read-reply (pr-str [{:title "x"}]) ["c1"]))]
      (is (= :invalid (:reason f)))
      (is (re-find #"1 " (:message f)))))
  (testing "an explicit [] is the model's answer that nothing is supported, not a failure"
    (is (= {:hypotheses []} (hyp/read-reply "[]" ["c1"]))))
  (testing "a good answer"
    (is (= {:hypotheses [good]} (hyp/read-reply (pr-str [good]) ["c1"])))))

(defspec any-reply-reads-to-valid-hypotheses-and-never-throws 200
  (prop/for-all [s (gen/one-of [gen/string
                                (gen/fmap pr-str (gen/vector gen/any-equatable))
                                (gen/fmap #(pr-str [(assoc good :falsify %)]) gen/any-equatable)
                                (gen/return (pr-str [good]))])]
    (let [out (hyp/parse-reply s ["c1"])]
      (and (vector? out) (every? #(m/validate hyp/Hypothesis %) out)))))

;; =============================================================================
;; Parking for review, routed
;; =============================================================================

(def group-multi {:tool "code" :command "multi" :tool-cmd "code/multi" :key "abc123abc123"
                  :entries [code-a]})

(deftest parked-entries-sit-in-the-review-queue
  (let [e (hyp/hypothesis->entry good group-multi)]
    (is (= hyp/candidate-type (:type e)))
    (is (set/subset? #{hyp/family-tag hyp/queue-tag "requested-type:friction-hypothesis"
                       "hyp-evidence:abc123abc123" "hyp-surface:code/multi"
                       "variant-kind:error-text" "hyp-cites:c1x1"}
                     (set (:tags e))))
    (is (= "hive-carto" (:project-id e)) "scoped to the tool's owner")
    (is (= (:title good) (hyp/title-of e)))
    (is (= #{"abc123abc123"} (hyp/evidence-keys [e])))
    (is (= #{"c1x1"} (hyp/covered-citations [e])))))

(deftest text-variants-are-lab-ready-code-goes-to-kanban
  (let [text (set (:tags (hyp/hypothesis->entry good group-multi)))
        code (set (:tags (hyp/hypothesis->entry code-change group-multi)))]
    (is (contains? text hyp/lab-ready-tag))
    (is (not (contains? text hyp/kanban-route-tag)))
    (is (contains? code hyp/kanban-route-tag))
    (is (not (contains? code hyp/lab-ready-tag)))))

;; =============================================================================
;; Generation through the ports
;; =============================================================================

(defrecord StubStore [entries]
  ports/IMemoryStore
  (add-entry! [_ e]
    (let [id (str "h" (inc (count @entries)))]
      (swap! entries assoc id (assoc e :id id))
      id))
  (query-entries [_ {:keys [type tags limit]}]
    (->> (vals @entries)
         (filter #(or (nil? type) (= (name type) (name (:type %)))))
         (filter #(set/subset? (set tags) (set (map str (:tags %)))))
         (take (or limit 100))
         vec)))

(defrecord StubHypothesizer [answers calls]
  hz/IHypothesizer
  (hypothesize [_ group]
    (swap! calls conj (:tool-cmd group))
    (get answers (:tool-cmd group) [])))

(defn- store-with [& es] (->StubStore (atom (into {} (map (juxt :id identity)) es))))

(deftest generates-once-per-evidence-set
  (let [store (store-with code-a)
        model (->StubHypothesizer {"code/multi" [good]} (atom []))
        r1    (fs/hypothesize! store model 3)
        r2    (fs/hypothesize! store model 3)]
    (is (= 1 (count (:written r1))))
    (is (true? (:lab-ready (first (:written r1)))))
    (is (= [] (:asked r2)) "the parked hypothesis carries the evidence key")
    (is (= ["code/multi"] @(:calls model)) "the model is asked once")
    (is (= 1 (count (fs/pending-hypotheses store 10))))))

(deftest a-new-report-re-asks-only-its-own-tool-cmd
  (let [store (store-with code-a)
        model (->StubHypothesizer {"code/multi" [good]
                                   "code/write-form" [(assoc good :evidence-ids ["c2"])]} (atom []))]
    (fs/hypothesize! store model 3)
    (swap! (:entries store) assoc "c2" code-b)
    (let [r (fs/hypothesize! store model 3)]
      (is (= 1 (count (:asked r))))
      (is (= ["code/multi" "code/write-form"] @(:calls model))
          "code/multi is not re-asked: its evidence is unchanged"))))

(deftest covered-reports-do-not-reask-a-grown-group
  (testing "a group whose every report is already cited is skipped even under a new key"
    (let [store (store-with code-a)
          model (->StubHypothesizer {"code/multi" [good]} (atom []))]
      (fs/hypothesize! store model 3)
      (swap! (:entries store) update-in ["c1" :tags] conj "noise")
      (is (= [] (:asked (fs/hypothesize! store model 3))))))
  (testing "legacy hypotheses (no hyp-cites tags) cover their Evidence ids"
    (let [legacy {:id "old" :type hyp/candidate-type :tags [hyp/family-tag "hyp-evidence:zzz"]
                  :content "friction-hypothesis: old\n\nEvidence: c1"}
          store  (store-with code-a legacy)]
      (is (= [] (:asked (fs/hypothesize! store (->StubHypothesizer {} (atom [])) 3)))))))

(deftest a-silent-model-is-reported-empty
  (let [store (store-with code-a)
        r     (fs/hypothesize! store (->StubHypothesizer {} (atom [])) 3)]
    (is (= [] (:written r)))
    (is (= (:asked r) (:empty r)))
    (testing "skip-keys stop a re-ask within the process"
      (is (= [] (:asked (fs/hypothesize! store (->StubHypothesizer {} (atom [])) 3 (set (:empty r)))))))))

;; =============================================================================
;; Choosing the model
;; =============================================================================

(deftest the-model-is-a-config-choice
  (testing "the synthesis chain, by name"
    (let [h (hz/from-config {:backend :synthesis} {:backend-fn (fn [model] {:model model})})]
      (is (instance? hive_knowledge.friction.hypothesizer.LLMHypothesizer h))
      (is (= {:model nil} (:backend h)))))
  (testing "synthesis with a model override"
    (is (= {:model "glm"} (:backend (hz/from-config {:backend :synthesis :model "glm"}
                                                    {:backend-fn (fn [m] {:model m})})))))
  (testing "a stronger model rides the claude CLI on OAuth"
    (let [seen (atom nil)
          h    (hz/from-config {:backend "claude-cli" :model "opus"}
                               {:run-fn (fn [argv _] (reset! seen argv) {:exit 0 :out (pr-str [good])})})]
      (is (= [good] (hz/hypothesize h group-multi)))
      (is (= ["claude" "-p" "--model" "opus"] (subvec @seen 0 4)))
      (is (= #{"ANTHROPIC_API_KEY" "ANTHROPIC_AUTH_TOKEN" "ANTHROPIC_BASE_URL"}
             (set hz/oauth-stripped-env)))))
  (testing "a failed CLI run throws, never reads as no hypotheses"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"claude cli exited 1"
          (hz/hypothesize (hz/from-config {:backend :claude-cli}
                                          {:run-fn (fn [_ _] {:exit 1 :out ""})})
                          group-multi))))
  (testing "an LLM reply goes through the same reader"
    (let [h (hz/->LLMHypothesizer :b (fn [_ _ _] {:type :text :content (pr-str [good])}))]
      (is (= [good] (hz/hypothesize h group-multi))))))
