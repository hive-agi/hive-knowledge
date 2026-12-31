;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.friction.hypothesizer
  "Port + adapters: who turns an evidence group into hypotheses.

   IHypothesizer is the seam: friction.store calls it, a test hands in a stub,
   the live addon hands in the adapter the config chooses:

     [:friction :hypothesizer] {:backend :claude-cli :model \"opus\"}  ; default
       see below; opus is the funded route.

     [:friction :hypothesizer] {:backend :synthesis}
       LLMHypothesizer over the synthesis chain's model (soft-resolved host
       LLMBackend `chat`, the same factory crystal synthesis uses). :model
       overrides the chain's primary model.

     [:friction :hypothesizer] {:backend :claude-cli :model \"sonnet\"}
       ClaudeCliHypothesizer: the `claude` CLI in print mode on the OAuth
       subscription login. Strong Claude models go through here only: the
       subprocess environment has every Anthropic API-key variable removed.

   No host namespace is required at load time."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-knowledge.crystal.synthesis :as synthesis]
            [hive-knowledge.friction.hypothesis :as hyp]
            [hive-knowledge.host.llm :as llm]
            [taoensso.timbre :as log]
            [hive-knowledge.host.cloak :as llm-policy]
            [malli.core :as m]))

(defprotocol IHypothesizer
  (hypothesize [this group]
    "Hypotheses (friction.hypothesis/Hypothesis) about GROUP
     {:tool :command :tool-cmd :key :entries}; [] only when the model says
     none is supported. Throws when the model call fails or the answer is
     empty or unreadable; ex-data :reason names which."))

(defn- fail!
  "Throw the per-group failure REASON with MESSAGE: store/ask-group records it
   in :errors with the model and provider, never as an empty group."
  [reason message]
  (throw (ex-info message {:reason reason})))

(defn- parse
  "The hypotheses in TEXT about GROUP; throws {:reason ..} when the answer
   is empty, unparseable or holds no valid hypothesis. An explicit [] is []."
  [text group]
  (let [{:keys [hypotheses failure]}
        (hyp/read-reply text (map :id (:entries group)) (select-keys group [:tool :command]))]
    (if failure
      (fail! (:reason failure) (:message failure))
      hypotheses)))

;; =============================================================================
;; Synthesis-chain adapter (default)
;; =============================================================================

(defn- text-reply
  "The text of a chat REPLY. A provider error (an :error map: HTTP status,
   quota, refusal by the route) or a non-text reply throws with its reason;
   blank text is returned and read as an empty answer by parse."
  [reply]
  (let [{:keys [type content error]} (when (map? reply) reply)]
    (cond
      (= :text type) (str content)
      (or error (= :error type))
      (fail! :provider-error (str "provider answered an error: "
                                  (pr-str (select-keys reply [:error :status :message :code]))))
      :else (fail! :non-text-reply (str "the model answered no text: "
                                        (pr-str (if (map? reply) (or type (keys reply)) reply)))))))

(defrecord LLMHypothesizer [backend chat-fn]
  IHypothesizer
  (hypothesize [_ group]
    (if-not (llm-policy/allowed? (llm-policy/current-gate) (:entries group)
                                 (llm-policy/provider-of nil backend))
      (do (log/info "friction hypothesizer: skipped by enclave llm policy")
          [])
      (parse (text-reply ((or chat-fn llm/chat) backend (hyp/prompt-messages group) nil)) group))))

(defn- with-identity [hypothesizer [provider model]]
  (assoc hypothesizer :model (some-> model str) :provider (some-> provider name)))

(defn llm-hypothesizer
  "LLMHypothesizer over the synthesis chain's primary model (or MODEL), nil
   when no backend can be built. It carries the resolved :model and :provider."
  ([] (llm-hypothesizer nil))
  ([model]
   (try
     (some-> (synthesis/backend-for (or model (synthesis/primary-model)))
             (->LLMHypothesizer nil)
             (with-identity (synthesis/resolve-provider-model model)))
     (catch Throwable t
       (log/warn "friction hypothesizer: no model backend:" (ex-message t))
       nil))))

(defn identity-of
  "{:model :provider} HYPOTHESIZER calls, nil values when it does not say."
  [hypothesizer]
  {:model    (some-> (:model hypothesizer) str)
   :provider (some-> (:provider hypothesizer) name)})

;; =============================================================================
;; Claude CLI adapter (OAuth only)
;; =============================================================================

(def oauth-stripped-env
  "Environment variables removed from the `claude` subprocess, so it can only
   authenticate with the OAuth subscription login."
  ["ANTHROPIC_API_KEY" "ANTHROPIC_AUTH_TOKEN" "ANTHROPIC_BASE_URL"])

(defn cli-argv
  "The `claude` print-mode argv for MODEL and the flattened PROMPT."
  [model prompt]
  ["claude" "-p" "--model" (str model) "--output-format" "text" prompt])

(defn messages->prompt
  "One print-mode prompt from chat MESSAGES."
  [messages]
  (str/join "\n\n" (map (fn [{:keys [role content]}] (str (str/upper-case role) ":\n" content)) messages)))

(defn run-claude-cli
  "Run ARGV with the API-key variables removed. Returns {:exit :out}."
  [argv timeout-ms]
  (let [pb   (doto (ProcessBuilder. ^java.util.List argv) (.redirectErrorStream false))
        env  (.environment pb)
        _    (doseq [k oauth-stripped-env] (.remove env k))
        proc (.start pb)
        out  (future (slurp (io/reader (.getInputStream proc))))]
    (.close (.getOutputStream proc))
    (if (.waitFor proc timeout-ms java.util.concurrent.TimeUnit/MILLISECONDS)
      {:exit (.exitValue proc) :out @out}
      (do (.destroyForcibly proc) {:exit -1 :out "" :timeout true}))))

(defrecord ClaudeCliHypothesizer [model run-fn timeout-ms]
  IHypothesizer
  (hypothesize [_ group]
    (let [{:keys [exit out timeout]} ((or run-fn run-claude-cli)
                                      (cli-argv model (messages->prompt (hyp/prompt-messages group)))
                                      (or timeout-ms 300000))]
      (if (zero? exit)
        (parse out group)
        (throw (ex-info (if timeout
                          "claude cli timed out"
                          (str "claude cli exited " exit))
                        {:exit exit :reason :provider-error}))))))

;; =============================================================================
;; Choice
;; =============================================================================

(def default-cli-model
  "Opus: the funded normal-work route (routing an earlier design decision), on the OAuth subscription via the claude CLI."
  "opus")

(def default-config
  "The hypothesizer used when [:friction :hypothesizer] is unset: opus on
   the claude CLI. The unnamed synthesis default answered empty for every
   group on 2026-11-20; {:backend :synthesis} still selects it."
  {:backend :claude-cli :model default-cli-model})

(defn from-config
  "The IHypothesizer CONFIG names ({:backend :synthesis|:claude-cli :model ..
   :timeout-ms ..}), nil when it cannot be built. OPTS {:run-fn :backend-fn}
   are the subprocess and backend-factory ports, for tests. The answer
   carries the resolved :model and :provider."
  ([config] (from-config config nil))
  ([config {:keys [run-fn backend-fn]}]
   (let [{:keys [backend model timeout-ms]} (if (some? (:backend config)) config (merge default-config config))]
     (case (some-> backend name keyword)
       :claude-cli (-> (->ClaudeCliHypothesizer (or model default-cli-model) run-fn timeout-ms)
                       (with-identity [:claude-cli (or model default-cli-model)]))
       :synthesis  (if backend-fn
                     (some-> (backend-fn model) (->LLMHypothesizer nil)
                             (with-identity (synthesis/resolve-provider-model model)))
                     (llm-hypothesizer model))
       (do (log/warn "friction hypothesizer: unknown backend" backend) nil)))))

(defn configured
  "The hypothesizer the host config chooses ([:friction :hypothesizer])."
  []
  (from-config (llm/get-in-config [:friction :hypothesizer])))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Hypothesizer
  "An IHypothesizer. Generates a null adapter that answers no hypotheses."
  [:fn {:error/message "should satisfy IHypothesizer"
        :gen/schema :nil
        :gen/fmap (fn [_] (reify IHypothesizer (hypothesize [_ _] [])))}
   #(satisfies? IHypothesizer %)])

(def ^:private Config
  "The backend is read through `name`, so a string names it as well as a
   keyword (config EDN and MCP params send either); an unknown one answers nil."
  [:maybe [:map
           [:backend {:optional true}
            [:maybe [:or [:keyword {:gen/elements [:synthesis :claude-cli :nope]}]
                     [:string {:gen/elements ["synthesis" "claude-cli" "nope"]}]]]]
           [:model {:optional true} [:maybe :string]]
           [:timeout-ms {:optional true} [:maybe :int]]]])

(def ^:private Ports
  "The test ports from-config takes. backend-fn answers an opaque LLM backend
   (whatever host.llm/chat accepts: a record, a map, a keyword) or nil, so its
   return is the one deliberately open position here."
  [:maybe [:map
           [:run-fn {:optional true} [:maybe ifn?]]
           [:backend-fn {:optional true} [:maybe [:=> [:cat [:maybe :string]] :any]]]]])

(m/=> llm-hypothesizer [:function
                        [:=> [:cat] [:maybe Hypothesizer]]
                        [:=> [:cat [:maybe :string]] [:maybe Hypothesizer]]])
(m/=> cli-argv [:=> [:cat [:maybe :string] :string] [:vector :string]])
(m/=> messages->prompt [:=> [:cat [:sequential [:map [:role :string] [:content [:maybe :string]]]]] :string])
(m/=> run-claude-cli [:=> [:cat [:sequential {:min 1} :string] nat-int?]
                      [:map [:exit :int] [:out :string] [:timeout {:optional true} :boolean]]])
(m/=> from-config [:function
                   [:=> [:cat Config] [:maybe Hypothesizer]]
                   [:=> [:cat Config Ports] [:maybe Hypothesizer]]])
(m/=> configured [:=> [:cat] [:maybe Hypothesizer]])
(m/=> identity-of [:=> [:cat [:maybe [:map [:model {:optional true} :any]
                                        [:provider {:optional true} [:maybe [:or :keyword :string :symbol]]]]]]
                   [:map [:model [:maybe :string]] [:provider [:maybe :string]]]])
