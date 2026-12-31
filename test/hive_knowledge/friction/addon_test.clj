;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.friction.addon-test
  "The memory command=friction / friction-hypothesize handlers, reached the
   way the host reaches them: through the hive-addon command registry the
   addon contributes to, with a stub store installed in the hive-spi store
   registry and a stub hypothesizer handed in through its port."
  (:require [clojure.edn :as edn]
            [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.registry.commands :as addon-cmds]
            [hive-spi.memory.ports :as ports]
            [hive-spi.memory.registry :as registry]
            [hive-knowledge.friction.addon :as addon]
            [hive-knowledge.friction.hypothesis :as hyp]
            [hive-knowledge.friction.hypothesizer :as hz]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(defrecord StubStore [entries]
  ports/IMemoryStore
  (add-entry! [_ entry]
    (let [id (str "e" (inc (count @entries)))]
      (swap! entries assoc id (assoc entry :id id))
      id))
  (get-entry [_ id] (get @entries id))
  (update-entry! [_ id updates]
    (when (contains? @entries id)
      (get (swap! entries update id merge updates) id)))
  (query-entries [_ {:keys [type tags limit]}]
    (->> (vals @entries)
         (filter #(or (nil? type) (= (name type) (name (:type %)))))
         (filter #(set/subset? (set tags) (set (map str (:tags %)))))
         (take (or limit 100))
         vec)))

(defrecord RecordingStore [delegate calls]
  ports/IMemoryStore
  (add-entry! [_ entry] (ports/add-entry! delegate entry))
  (get-entry [_ id]
    (swap! calls conj [:get id])
    (ports/get-entry delegate id))
  (update-entry! [_ id updates]
    (swap! calls conj [:update id updates])
    (ports/update-entry! delegate id updates))
  (query-entries [_ opts] (ports/query-entries delegate opts)))

(def ^:dynamic *store* nil)

(use-fixtures :each
  (fn [t]
    (let [store (->StubStore (atom {}))]
      (registry/set-store! store)
      (addon-cmds/contribute! "memory" addon/contributor addon/commands)
      (try (binding [*store* store] (t))
           (finally
             (addon-cmds/retract! "memory" addon/contributor)
             (registry/unregister-store! :default))))))

(defn- call
  "Dispatch PARAMS to the contributed memory command, as the host does, and
   read the EDN reply back."
  [cmd params]
  (let [{:keys [handler]} (get (addon-cmds/get-commands "memory") cmd)]
    (edn/read-string (:text (handler (assoc params :command cmd))))))

;; =============================================================================
;; Bug (a): `tool` / `content` did not arrive as the report's tool / observed
;; =============================================================================

(deftest tool-and-content-are-accepted-as-aliases
  (testing "the call that failed live: tool=git kind=unclear-error"
    (let [r (call "friction" {:tool "git" :kind "unclear-error"
                              :content "commit refused with no reason"})]
      (is (= :recorded (:status r)))
      (is (= "hive-git" (:project-id (get @(:entries *store*) (:id r))))
          "routed to the tool's owner")))
  (testing "the canonical names still work and win over the aliases"
    (let [r (call "friction" {:target_tool "memory" :tool "git" :target_command "add"
                              :kind "bug" :observed "ack carries no id"})]
      (is (= :recorded (:status r)))
      (is (some #{"tool-cmd:memory/add"} (:tags (get @(:entries *store*) (:id r))))))))

(deftest an-invalid-report-names-the-params-to-send
  (let [r (call "friction" {:kind "unclear-error"})]
    (is (= :invalid (:status r)))
    (is (= #{"target_tool (alias tool)" "observed (alias content)"} (set (keys (:errors r))))
        "errors are keyed by the call params, never internal fields")
    (is (some #{"target_command"} (:accepted r)))
    (is (str/starts-with? (:example r) "memory command=friction target_tool="))
    (is (some #{"unclear-error"} (:kinds r)))))

(deftest an-invalid-report-lists-every-enum-and-every-bad-field-at-once
  ;; an earlier bug report: the enum values of agent_kind and cost
  ;; appeared only in the validation error, never in :accepted or the example,
  ;; and a report took three tries.
  (let [r (call "friction" {:tool "git" :kind "oops" :cost "huge" :agent_kind "robot"
                            :origin "dream" :observed "x"})]
    (is (= :invalid (:status r)))
    (is (= #{"kind" "cost" "agent_kind" "origin"} (set (keys (:errors r))))
        "every invalid field in one pass")
    (is (= {"kind"       ["bug" "wrong-doc" "missing-capability" "unclear-error" "param-shape"
                          "slow" "discoverability" "praise"]
            "cost"       ["blocked" "detour" "papercut" "none"]
            "agent_kind" ["ling" "swarm" "hivemind" "coordinator" "human"]
            "origin"     ["explicit" "retro" "auto"]}
           (:enums r))
        "every enum param with its allowed values, keyed by the param name"))
  (testing "the enums are there even when only a required field is missing"
    (let [r (call "friction" {:kind "bug"})]
      (is (= ["blocked" "detour" "papercut" "none"] (get-in r [:enums "cost"])))
      (is (= ["ling" "swarm" "hivemind" "coordinator" "human"] (get-in r [:enums "agent_kind"]))))))

(deftest resolve-command-updates-in-place-and-hides-from-open-views
  (let [created (call "friction" {:tool "git" :kind "bug" :observed "cannot push"})
        id (:id created)
        before (get @(:entries *store*) id)
        calls (atom [])
        recorder (->RecordingStore *store* calls)]
    (registry/set-store! recorder)
    (let [r (call "friction-resolve" {:id id :resolution "duplicate"
                                      :duplicate_of "card-9" :ref "PR-4" :note "same"})]
      (is (= :resolved (:status r)))
      (is (= id (:id r)))
      (is (= [:get id] (first @calls)))
      (is (= [:update id] (subvec (second @calls) 0 2)))
      (is (= #{:tags} (set (keys (nth (second @calls) 2)))))
      (is (= (:content before) (:content (get @(:entries *store*) id))))
      (is (some #{"friction-duplicate-of:card-9"} (:tags (get @(:entries *store*) id))))
      (is (empty? (:frictions (call "friction-list" {}))))
      ;; Prime the generation interval so the catchup test does not launch an
      ;; unrelated background hypothesizer that races the other handler test.
      (addon/run-hypothesize! 0 {:store recorder
                                 :hypothesizer (reify hz/IHypothesizer
                                                 (hypothesize [_ _] []))})
      (is (empty? (:open ((:block/fn addon/block) {}))))
      (is (= :invalid (:status (call "friction-resolve" {:id id :resolution "fixed"}))))
      (is (= :invalid (:status (call "friction-resolve" {:id "missing" :resolution "fixed"})))))))

(deftest resolve-invalid-params-never-write
  (let [id (:id (call "friction" {:tool "git" :kind "bug" :observed "failed"}))
        calls (atom [])]
    (registry/set-store! (->RecordingStore *store* calls))
    (doseq [params [{:resolution "fixed"}
                    {:id id :resolution "other"}
                    {:id id :resolution "duplicate"}
                    {:id id :resolution "fixed" :ref "  " :branch "staging"}
                    {:id id :resolution "fixed"}
                    {:id id :resolution "fixed" :ref "c0ffee"}
                    {:id id :resolution "fixed" :branch "staging"}]]
      (let [r (call "friction-resolve" params)]
        (is (= :invalid (:status r)) (pr-str params))
        (is (map? (:errors r)))
        (is (some #{"resolution"} (:required r)))))
    (is (not-any? #(= :update (first %)) @calls))
    (is (some #{"friction-status:open"} (:tags (get @(:entries *store*) id))))))

(deftest a-fixed-resolution-records-where-the-fix-lives
  (let [id (:id (call "friction" {:tool "git" :kind "bug" :observed "push hangs"}))
        r  (call "friction-resolve" {:id id :resolution "fixed" :ref "PR #7 (abc1234)" :branch "staging"})
        tags (set (:tags (get @(:entries *store*) id)))]
    (is (= :resolved (:status r)))
    (is (= {:ref "PR #7 (abc1234)" :branch "staging"} (select-keys r [:ref :branch])))
    (is (contains? tags "friction-resolution-ref:PR #7 (abc1234)"))
    (is (contains? tags "friction-resolution-branch:staging")
        "a staging-only fix is recorded as staging-only")))

(deftest the-advertised-params-declare-the-aliases
  (let [params (get-in (addon-cmds/get-commands "memory") ["friction" :params])]
    (is (every? #(contains? params %) ["target_tool" "tool" "observed" "kind"]))
    (is (not (contains? params "command")) "command is the dispatch key, never a report field")))

;; =============================================================================
;; friction-hypothesize, end to end
;; =============================================================================

(def good
  {:title "Error names the internal field" :hypothesis "the handler reports malli paths"
   :proposed-change "name the call param in the error"
   :variant-kind :error-text :surface {:tool "git" :command "commit" :text-ref "error:invalid"}
   :variant-text "commit refused: nothing staged. Pass files=[...] or all=true."
   :falsify {:metric :calls-to-first-success :direction :decrease
             :task-selector "tasks that commit with nothing staged"}
   :experiment {:kind :lab :ref "error-text arms over tasks that commit with nothing staged"}
   :confidence :medium})

(defrecord EchoHypothesizer [calls]
  hz/IHypothesizer
  (hypothesize [_ group]
    (swap! calls conj (:tool-cmd group))
    [(assoc good :evidence-ids (mapv :id (:entries group)))]))

(deftest hypothesize-parks-lab-ready-hypotheses-per-tool-cmd
  (call "friction" {:tool "git" :target_command "commit" :kind "unclear-error" :observed "refused"})
  (call "friction" {:tool "git" :target_command "push" :kind "slow" :observed "hangs"})
  (let [calls (atom [])
        r     (addon/run-hypothesize! 5 {:store *store* :hypothesizer (->EchoHypothesizer calls)})]
    (is (= :ok (:status r)))
    (is (= #{"git/commit" "git/push"} (set @calls)) "one group per tool-cmd")
    (is (every? :lab-ready (:written r)))
    (let [parked (filter #(= hyp/candidate-type (:type %)) (vals @(:entries *store*)))]
      (is (= 2 (count parked)))
      (is (every? #(some #{hyp/lab-ready-tag} (:tags %)) parked)))
    (testing "a new report on git/push re-asks only git/push"
      (reset! calls [])
      (call "friction" {:tool "git" :target_command "push" :kind "bug" :observed "wrong remote"})
      (addon/run-hypothesize! 5 {:store *store* :hypothesizer (->EchoHypothesizer calls)})
      (is (= ["git/push"] @calls)))))

(defn- llm-hz
  "The synthesis adapter over a stub chat-fn, named as from-config names it."
  [chat-fn]
  (-> (hz/->LLMHypothesizer :stub-backend chat-fn)
      (assoc :model "stub-model" :provider "stub-provider")))

(defn- report-two-groups! []
  (call "friction" {:tool "git" :target_command "commit" :kind "unclear-error" :observed "refused"})
  (call "friction" {:tool "git" :target_command "push" :kind "slow" :observed "hangs"}))

(defn- parked []
  (filter #(= hyp/candidate-type (:type %)) (vals @(:entries *store*))))

(deftest a-model-that-throws-for-every-group-is-degraded
  (report-two-groups!)
  (let [r (addon/run-hypothesize!
           5 {:store *store*
              :hypothesizer (llm-hz (fn [_ _ _] (throw (ex-info "rate limited" {}))))})]
    (is (= :degraded (:status r)))
    (is (empty? (:written r)))
    (is (empty? (:empty r)) "a failed group is never read as empty")
    (is (= #{"git/commit" "git/push"} (set (map :tool (:errors r)))))
    (is (every? #(= {:model "stub-model" :provider "stub-provider" :message "rate limited"}
                    (select-keys % [:model :provider :message]))
                (:errors r)))
    (is (empty? (parked)))))

(deftest a-model-that-throws-for-one-group-of-two-is-ok
  (report-two-groups!)
  (let [r (addon/run-hypothesize!
           5 {:store *store*
              :hypothesizer (llm-hz (fn [_ messages _]
                                      (if (str/includes? (pr-str messages) "git/push")
                                        (throw (ex-info "timeout" {}))
                                        {:type :text
                                         :content (pr-str [(assoc good :evidence-ids
                                                                  (vec (re-seq #"e\d+" (pr-str messages))))])})))})]
    (is (= :ok (:status r)))
    (is (= ["git/commit"] (mapv :tool (:written r))))
    (is (= [{:tool "git/push" :model "stub-model" :provider "stub-provider" :message "timeout"
             :reason :call-failed}]
           (mapv #(dissoc % :key) (:errors r))))
    (is (empty? (:empty r)))
    (is (= 1 (count (parked))))))

(deftest an-empty-answer-is-a-per-group-error-not-silence
  (testing "the live bug: every group answered empty text and the run said :ok"
    (report-two-groups!)
    (let [r (addon/run-hypothesize!
             5 {:store *store*
                :hypothesizer (llm-hz (fn [_ _ _] {:type :text :content ""}))})]
      (is (= :degraded (:status r)))
      (is (empty? (:written r)))
      (is (empty? (:empty r)) "an empty answer is a failure, never 'no hypotheses'")
      (is (= #{"git/commit" "git/push"} (set (map :tool (:errors r)))))
      (is (every? #(= {:reason :empty-answer :model "stub-model" :provider "stub-provider"}
                      (select-keys % [:reason :model :provider]))
                  (:errors r)))
      (is (= {:model "stub-model" :provider "stub-provider"} (select-keys r [:model :provider])))
      (is (empty? (parked))))))

(deftest a-provider-error-and-a-refusal-name-their-reason
  (report-two-groups!)
  (let [r (addon/run-hypothesize!
           5 {:store *store*
              :hypothesizer (llm-hz (fn [_ messages _]
                                      (if (str/includes? (pr-str messages) "git/push")
                                        {:error :provider/http :status 402 :message "payment required"}
                                        {:type :text :content "I can't help with that."})))})
        by-tool (into {} (map (juxt :tool identity)) (:errors r))]
    (is (= :degraded (:status r)))
    (is (= :provider-error (get-in by-tool ["git/push" :reason])))
    (is (re-find #"402" (get-in by-tool ["git/push" :message])))
    (is (= :unparseable (get-in by-tool ["git/commit" :reason])))
    (is (re-find #"can't help" (get-in by-tool ["git/commit" :message])))))

(deftest a-model-that-answers-names-itself
  (report-two-groups!)
  (let [r (addon/run-hypothesize!
           5 {:store *store*
              :hypothesizer (llm-hz (fn [_ messages _]
                                      {:type :text
                                       :content (pr-str [(assoc good :evidence-ids
                                                                (vec (re-seq #"e\d+" (pr-str messages))))])}))})]
    (is (= :ok (:status r)))
    (is (= {:model "stub-model" :provider "stub-provider"} (select-keys r [:model :provider])))
    (is (= #{"git/commit" "git/push"} (set (map :tool (:written r)))))
    (is (= [] (:errors r) (:empty r)))))

;; =============================================================================
;; Facets over the `m/=>` contracts
;; =============================================================================

(hst/deftrifecta-from-schema params->report-law
  hive-knowledge.friction.addon/params->report
  {:in        addon/FrictionParams
   :out       [:map [:cost :keyword] [:origin :keyword]]
   ;; canonical names win over aliases, text is trimmed, enums lower-cased,
   ;; cost and origin default; `command` is never read
   :rel       (fn [p r]
                (let [t  #(when-not (str/blank? (some-> % name)) (str/trim (str %)))
                      kw #(when-not (str/blank? (some-> % name)) (keyword (str/lower-case (name %))))]
                  (and (= (:tool r) (or (t (:target_tool p)) (t (:tool p))))
                       (= (:observed r) (or (t (:observed p)) (t (:content p)) (t (:message p))))
                       (= (:kind r) (kw (:kind p)))
                       (= (:cost r) (or (kw (:cost p)) :papercut))
                       (= (:origin r) (or (kw (:origin p)) :explicit)))))
   :num-tests 200})

(hst/deftrifecta-from-schema review-preview-law
  hive-knowledge.friction.addon/review-preview
  {:in        [:vector {:max 4} [:map [:id [:enum "h1" "h2"]]
                                 [:content [:enum "friction-hypothesis: A\nx" "friction-hypothesis: B"]]
                                 [:tags [:vector {:max 2} [:enum "tool:git" "lab-ready"]]]]]
   :out       [:vector :string]
   ;; one line per entry, in order, ending with its id
   :rel       (fn [es out] (= (map :id es) (map #(peek (str/split % #" ")) out)))
   :num-tests 100})

;; :silent pins only the status. The addon remembers, per process, the
;; evidence keys a silent model was already asked about (`hypothesis-state`),
;; so that memory is cleared first.
(deftest-golden handler-replies-golden
  "test/golden/friction/addon-replies.edn"
  {:recorded (dissoc (call "friction" {:tool "git" :kind "bug" :observed "push hangs"}) :id)
   :sighted  (dissoc (call "friction" {:tool "git" :kind "bug" :observed "push hangs" :cost "blocked"}) :id)
   :invalid  (:errors (call "friction" {:tool "git" :kind "mood"}))
   :list     (count (:frictions (call "friction-list" {:limit 3})))
   :resolve  (call "friction-resolve" {:resolution "fixed"})
   :review   (dissoc (call "friction-review" {}) :resolve)
   :silent   (:status (do (swap! @#'addon/hypothesis-state assoc :empty-keys #{})
                          (addon/run-hypothesize! 1 {:store *store*
                                                     :hypothesizer (reify hz/IHypothesizer (hypothesize [_ _] []))})))})
