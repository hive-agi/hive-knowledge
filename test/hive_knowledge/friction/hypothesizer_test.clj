(ns hive-knowledge.friction.hypothesizer-test
  "Facets for the hypothesizer port and its adapters. The subprocess and the
   model backend are ports (run-fn, backend-fn, chat-fn) handed in, never a
   redefinition of the real ones."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.friction.hypothesizer :as hz]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(hst/deftrifecta-from-schema cli-argv-law
  hive-knowledge.friction.hypothesizer/cli-argv
  {:in        [:cat [:maybe :string] :string]
   :out       [:vector {:min 7 :max 7} :string]
   ;; print mode, text output, the model and the prompt in their slots
   :rel       (fn [[model prompt] out]
                (and (= ["claude" "-p" "--model"] (subvec out 0 3))
                     (= (str model) (nth out 3))
                     (= prompt (peek out))))
   :num-tests 100})

(hst/deftrifecta-from-schema messages->prompt-law
  hive-knowledge.friction.hypothesizer/messages->prompt
  {:in        [:cat [:vector {:max 4} [:map [:role [:enum "system" "user"]]
                                       [:content [:string {:gen/elements ["a" "b c" ""]}]]]]]
   :out       :string
   ;; one ROLE: header line per message, in order, each followed by its content
   :rel       (fn [[msgs] out]
                (= (mapv #(str (str/upper-case (:role %)) ":") msgs)
                   (filterv #{"SYSTEM:" "USER:"} (str/split-lines out))))
   :num-tests 100})

(def ^:private one-hypothesis
  "[{:title \"t\" :hypothesis \"h\" :proposed-change \"p\" :variant-kind :code
     :surface {:tool \"git\"} :confidence :low :evidence-ids [\"e1\"]
     :falsify {:metric :pass :direction :increase :task-selector \"tasks that commit\"}
     :experiment {:kind :kpi :ref \"kpi commit-pass-rate\"}}]")

(def ^:private group {:tool "git" :tool-cmd "git" :entries [{:id "e1" :content "x" :tags []}]})

(defn- kind [h] (some-> h class .getSimpleName))

(deftest-golden from-config-golden
  "test/golden/friction/hypothesizer-from-config.edn"
  {:default      (kind (hz/from-config nil {:backend-fn (constantly :b)}))
   :no-backend   (kind (hz/from-config {:backend :synthesis} {:backend-fn (constantly nil)}))
   :cli-string   (kind (hz/from-config {:backend "claude-cli"} {}))
   :cli-model    (:model (hz/from-config {:backend :claude-cli} {}))
   :unknown      (kind (hz/from-config {:backend :nope} {}))
   :cli-ok       (mapv :title (hz/hypothesize (hz/from-config {:backend :claude-cli}
                                                              {:run-fn (fn [_ _] {:exit 0 :out one-hypothesis})})
                                              group))
   :cli-exit-1   (try (hz/hypothesize (hz/from-config {:backend :claude-cli}
                                                      {:run-fn (fn [_ _] {:exit 1 :out one-hypothesis})})
                                      group)
                      (catch clojure.lang.ExceptionInfo e (ex-message e)))
   :identity     (hz/identity-of (hz/from-config {:backend :claude-cli} {}))
   :llm-non-text (try (hz/hypothesize (hz/->LLMHypothesizer :b (fn [_ _ _] {:type :tool-call})) group)
                      (catch clojure.lang.ExceptionInfo e (:reason (ex-data e))))
   :llm-empty    (try (hz/hypothesize (hz/->LLMHypothesizer :b (fn [_ _ _] {:type :text :content ""})) group)
                      (catch clojure.lang.ExceptionInfo e (:reason (ex-data e))))
   :cli-empty    (try (hz/hypothesize (hz/from-config {:backend :claude-cli}
                                                      {:run-fn (fn [_ _] {:exit 0 :out "\n"})})
                                      group)
                      (catch clojure.lang.ExceptionInfo e (:reason (ex-data e))))})

(deftest the-default-is-opus-on-the-oauth-cli
  (testing "unset config routes to the funded route, and the answer names it"
    (is (= {:model "opus" :provider "claude-cli"} (hz/identity-of (hz/from-config nil {}))))
    (is (= "ClaudeCliHypothesizer" (kind (hz/from-config nil {})))))
  (testing "the synthesis chain is still one config line away"
    (is (= "LLMHypothesizer" (kind (hz/from-config {:backend :synthesis} {:backend-fn (constantly :b)}))))))

(deftest run-claude-cli-answers-exit-and-timeout
  (is (= {:exit 0 :out "hi\n"} (hz/run-claude-cli ["echo" "hi"] 5000)))
  (is (true? (:timeout (hz/run-claude-cli ["sleep" "5"] 50)))))

(deftest the-oauth-env-is-stripped
  (let [{:keys [out]} (hz/run-claude-cli ["env"] 5000)]
    (is (not-any? #(str/starts-with? % "ANTHROPIC_API_KEY=") (str/split-lines out)))))
