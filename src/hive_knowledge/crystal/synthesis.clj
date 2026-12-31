;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.crystal.synthesis
  "LLM-powered session synthesis for wrap and catchup intelligence.

   Replaces mechanical string concatenation with actual thinking:
   - Wrap: analyzes progress notes, commits, memory access patterns
     to extract insights, patterns, decisions, and open questions
   - Catchup: synthesizes 'what matters now' from loaded memories

   Uses the configured hive-mcp LLM backend.
   Configuration lives under :models:
   - :synthesis: primary model string or complete ordered model vector
   - :synthesis-fallback-models: ordered fallback model vector
   - :synthesis-max-retries: same-model retries per model
   - :synthesis-retry-delay-ms: initial exponential backoff delay
   - :synthesis-timeout-ms: per-attempt timeout
   - :synthesis-total-timeout-ms: whole synthesis budget

   SOLID-S: Single Responsibility — LLM synthesis only.
   SOLID-O: Open for extension — model and prompts are configurable."
  (:require [hive-knowledge.catchup.resolve :as resolve]
            [hive-knowledge.crystal.prompt-format :as pfmt]
            [hive-weave.parallel :as wp]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-knowledge.host.cloak :as llm-policy]
            [malli.core :as m]
            [hive-knowledge.crystal.lifecycle-schema :as ls]))

;; =============================================================================
;; Configuration
;; =============================================================================

(def ^:const default-synthesis-model
  "Primary default model for synthesis."
  "e2ee-deepseek-v4-flash")

(def ^:const synthesis-timeout-ms
  "Max time to wait for LLM synthesis before falling back.
   OpenRouter calls take 5-15s typically, budget 30s to be safe."
  30000)

(def ^:const default-synthesis-models
  ["e2ee-deepseek-v4-flash"
   "e2ee-qwen3-6-27b"
   "e2ee-gemma-4-26b-a4b-uncensored-p"
   "e2ee-qwen3-6-35b-a3b-uncensored-p"
   "e2ee-gemma-4-31b"
   "e2ee-venice-uncensored-24b-p"
   "e2ee-glm-5-2-p"
   "deepseek-v4-flash-0731"])

(def ^:private synthesis-providers
  "Provider prefixes recognized in configured model identifiers. Unknown prefixes
   remain part of the model name instead of silently changing provider."
  #{:venice :openrouter :anthropic :anthropic-oauth :kimi :chatgpt :codex :agy
    :openai :groq :together :fireworks :deepseek :mistral :xai :zai})

(defn provider-model
  "Resolve an explicit provider:model entry, or use the configured legacy backend.
   An unprefixed model has no implicit OpenRouter route."
  [default-provider model]
  (let [model (str model)
        separator (.indexOf model ":")
        candidate (when (pos? separator)
                    (keyword (subs model 0 separator)))]
    (if (and (contains? synthesis-providers candidate)
             (< (inc separator) (count model)))
      [candidate (subs model (inc separator))]
      [default-provider model])))

(declare get-synthesis-backend-type)

(def ^:const ^:private synthesis-max-retries
  1)

(def ^:const ^:private synthesis-retry-delay-ms
  250)

(def ^:const ^:private synthesis-total-timeout-ms
  120000)

(def ^:const ^:private max-memory-preview-chars
  "Max chars per memory entry preview in synthesis prompt.
   Keeps total prompt size bounded while providing meaningful context."
  300)

(def ^:const ^:private max-created-memories-in-prompt
  "Max created memories to include in synthesis prompt."
  20)

(def ^:const ^:private max-accessed-memories-in-prompt
  "Max accessed memories to include in synthesis prompt.
   Accessed set is typically larger, so sample fewer."
  15)

(defn- get-synthesis-models
  []
  (let [get-in-config       (resolve/try-resolve-sym
                             'hive-mcp.config.core/get-in-config)
        configured          (when get-in-config
                              (get-in-config [:models :synthesis]))
        configured-fallbacks (when get-in-config
                               (or (get-in-config
                                    [:models :synthesis-fallback-models])
                                   (get-in-config
                                    [:models :synthesis-fallbacks])))
        clean               (fn [models]
                              (->> models
                                   (map #(some-> % str str/trim))
                                   (remove str/blank?)
                                   distinct
                                   vec))
        configured-models   (when (sequential? configured)
                              (clean configured))
        primary-model      (when (and (some? configured)
                                      (not (sequential? configured)))
                              (clean [configured]))
        fallback-models    (cond
                             (sequential? configured-fallbacks)
                             (clean configured-fallbacks)

                             (some? configured-fallbacks)
                             (clean [configured-fallbacks])

                             :else
                             default-synthesis-models)
        models             (cond
                             (seq configured-models) configured-models
                             (seq primary-model) (clean (concat primary-model fallback-models))
                             (seq fallback-models) fallback-models
                             :else default-synthesis-models)
        default-provider   (get-synthesis-backend-type)]
    (mapv #(provider-model default-provider %) models)))

;; =============================================================================
;; Memory Resolution (IDs → content for prompt enrichment)
;; =============================================================================

(defn- resolve-memory-entry
  "Fetch a single memory entry by ID through `get-entry` ((fn [id]) -> entry
   or nil; nil = resolve/get-memory-entry) and shape it for the synthesis
   prompt. Returns {:id :content :type :tags :hive-knowledge.seal/kid} or
   nil; the kid (nil for plaintext) lets the enclave LLM gate see whose entry
   it is."
  [get-entry id]
  (when-let [entry ((or get-entry resolve/get-memory-entry) id)]
    (when (some? (:content entry))
      {:id id
       :content (let [c (str (:content entry))]
                  (subs c 0 (min max-memory-preview-chars (count c))))
       :type (:type entry)
       :tags (:tags entry)
       :hive-knowledge.seal/kid (llm-policy/entry-kid entry)})))

(defn- resolve-memory-entries
  "Batch-resolve memory IDs to content previews through `get-entry` (see
   resolve-memory-entry). Returns vec of {:id :content :type :tags}.
   Limits to max-count entries, resolves in parallel via bounded-pmap; each
   lookup runs inside the caller's dynamic bindings (its enclave context)."
  [get-entry ids max-count]
  (when (seq ids)
    (let [id-strs (cond
                    ;; memory-ids-created is [{:id str :timestamp str}]
                    (map? (first ids)) (keep :id ids)
                    ;; memory-ids-accessed is [str str ...]
                    :else ids)
          sampled (take max-count id-strs)]
      (->> sampled
           (wp/bounded-pmap {:concurrency 4 :timeout-ms 10000}
                            (bound-fn* #(resolve-memory-entry get-entry %)))
           (filterv some?)))))

(defn format-memory-entry-line
  "Format a single resolved memory entry as a markdown list item."
  [{:keys [id type content]}]
  (str "- [" (or id "?") "] (" (or type "?") ") " content))

(defn- format-memory-entries
  "Format resolved memory entries as prompt text."
  [entries label]
  (if (seq entries)
    (str "### " label " (" (count entries) " shown)\n"
         (->> entries
              (map format-memory-entry-line)
              (str/join "\n"))
         "\n")
    ""))

;; =============================================================================
;; LLM Call Infrastructure
;; =============================================================================

(defn- get-synthesis-backend-type
  "Configured backend type for unprefixed legacy synthesis models.
   No provider is guessed when this is unset; explicit provider:model entries
   work without a legacy backend setting. String config is accepted."
  []
  (some-> (when-let [get-in-config (resolve/try-resolve-sym 'hive-mcp.config.core/get-in-config)]
            (get-in-config [:models :synthesis-backend]))
          keyword))

(defn- synthesis-config-value
  [key]
  (when-let [get-in-config (resolve/try-resolve-sym
                            'hive-mcp.config.core/get-in-config)]
    (get-in-config [:models key])))

(defn- synthesis-config-int
  [keys default minimum]
  (let [configured (some synthesis-config-value keys)]
    (try
      (max minimum (Long/parseLong (str (or configured default))))
      (catch Exception _
        default))))

(defn- get-synthesis-retries
  []
  (synthesis-config-int [:synthesis-max-retries :synthesis-retries]
                        synthesis-max-retries
                        0))

(defn- get-synthesis-retry-delay-ms
  []
  (synthesis-config-int [:synthesis-retry-delay-ms]
                        synthesis-retry-delay-ms
                        0))

(defn- get-synthesis-timeout-ms
  []
  (synthesis-config-int [:synthesis-timeout-ms]
                        synthesis-timeout-ms
                        1))

(defn- get-synthesis-total-timeout-ms
  []
  (synthesis-config-int [:synthesis-total-timeout-ms]
                        synthesis-total-timeout-ms
                        1))

(defn backend-for
  "Build an LLM backend for `model` through the canonical host factory,
   hive-mcp.agent.cider/make-backend. `btype` is explicit or comes from
   [:models :synthesis-backend]; an absent or unsupported provider returns nil.
   No failed provider is silently substituted with OpenRouter.

   Public so every hive-knowledge caller that talks to a cheap model builds its
   backend the same way synthesis does, rather than each copying a factory call."
  ([model] (backend-for (get-synthesis-backend-type) model))
  ([btype model]
   (when-let [btype (some-> btype keyword)]
     (when-let [factory (resolve/try-resolve-sym 'hive-mcp.agent.cider/make-backend)]
       (try (factory btype {:model model})
            (catch Throwable e
              (log/warn "synthesis backend factory failed for type"
                        btype ":" (ex-message e))
              nil))))))

(defn primary-model
  "First model of the configured synthesis chain ([:models :synthesis], then
   the fallbacks, then the built-in defaults). Returns the model name, not its
   provider prefix, for existing callers that pair it with their own backend."
  []
  (second (first (get-synthesis-models))))

(defn resolve-provider-model
  "[provider model] the one-arity backend-for builds for MODEL (the chain's
   primary model when nil): the configured backend type and the model name."
  [model]
  [(get-synthesis-backend-type) (or model (primary-model))])

(defn- make-backend
  "Build a backend for synthesis calls. See `backend-for`."
  [[provider model]]
  (backend-for provider model))

(defn- llm-call-result
  ([backend messages]
   (llm-call-result (resolve/try-resolve-sym 'hive-mcp.agent.protocol/chat) backend messages))
  ([chat-fn backend messages]
   (try
     (if chat-fn
       (let [result  (chat-fn backend messages nil)
             content (:content result)]
         (if (and (= :text (:type result))
                  (string? content)
                  (not (str/blank? content)))
           {:status :ok
            :content content}
           {:status :failed
            :reason :empty-response
            :response-type (:type result)}))
       {:status :failed
        :reason :chat-unavailable})
     (catch Exception e
       (log/warn "LLM synthesis call failed:" (ex-message e))
       {:status :failed
        :reason :exception
        :http-status (:status (ex-data e))
        :exception e}))))

(defn- timed-llm-attempt
  ([backend messages timeout-ms]
   (timed-llm-attempt llm-call-result backend messages timeout-ms))
  ([call backend messages timeout-ms]
   (let [p (promise)
         f (bound-fn [] (deliver p (call backend messages)))
         t (doto (Thread. ^Runnable f "crystal-synthesis-llm-attempt")
             (.setDaemon true)
             (.start))
         v (deref p timeout-ms ::timeout)]
     (if (= v ::timeout)
       (do
         (.interrupt t)
         {:status :failed
          :reason :timeout})
       (or v
           {:status :failed
            :reason :no-result})))))

(defn host-synthesis-deps
  "The ports synthesis calls a provider through, on the host:
     :gate        enclave LLM gate (hive.cloak's ILlmGate, via hive-knowledge.host.cloak)
     :btype       backend type the provider description is built for
     :backend-for (fn [model]) -> backend or nil
     :models      ordered model chain
   and optionally, for tests and other hosts:
     :chat        (fn [backend messages tools]) -> {:type :text :content ..};
                  absent = the host's LLMBackend chat
     :attempt     (fn [backend messages timeout-ms]) -> attempt result"
  []
  {:gate        (llm-policy/current-gate)
   :btype       (get-synthesis-backend-type)
   :backend-for make-backend
   :models      (get-synthesis-models)})

;; =============================================================================
;; Wrap Synthesis Prompt
;; =============================================================================

(defn- retryable-synthesis-failure?
  [{:keys [reason http-status]}]
  (or (= reason :timeout)
      (= reason :no-result)
      (= reason :chat-unavailable)
      (= reason :empty-response)
      (= http-status 408)
      (= http-status 429)
      (and (number? http-status)
           (>= http-status 500))
      (and (= reason :exception)
           (nil? http-status))))

(defn- synthesis-backoff-ms
  [base retry-index]
  (min 5000
       (* (long base)
          (bit-shift-left 1 retry-index))))

(defn next-synthesis-models
  "Advance past this model, or all later models on a failed provider."
  [remaining provider-failed?]
  (let [provider (ffirst remaining)
        rest-models (next remaining)]
    (if provider-failed?
      (remove #(= provider (first %)) rest-models)
      rest-models)))

(defn- permitted-backend
  "{:backend b} when `deps`' enclave gate allows sending `entries` to the
   endpoint `b` reaches for `provider` (else `deps`' :btype), {:skip permit}
   when it does not."
  [deps entries provider backend]
  (let [res (llm-policy/permit (:gate deps) entries
                               (llm-policy/provider-of (or provider (:btype deps)) backend))]
    (if (= :allow (:decision res)) {:backend backend} {:skip res})))

(def ^:private loopback-probe
  "The most permissive provider there is: if the gate refuses even this, no
   provider may be called (:none or unknown) and no backend is built."
  {:type :ollama :url "http://localhost"})

(defn run-synthesis
  "Run `messages` through the model chain of [provider model] entries. With
   `deps` (see host-synthesis-deps, plus optional :attempt (fn [backend
   messages timeout-ms])) the enclave gate is asked for the memory `entries`
   the prompt carries before any provider is called: per model for its
   endpoint, and once up front (when even a loopback provider is refused no
   backend is built at all). A refused model is skipped like an unavailable
   one, without counting as an attempt. Returns {:content :model :latency-ms
   :attempts}, or {:skipped permit} when the gate refused every provider, or
   nil."
  ([messages]
   (run-synthesis (host-synthesis-deps) messages nil))
  ([deps messages entries]
   (let [started         (System/currentTimeMillis)
         deadline        (+ started (get-synthesis-total-timeout-ms))
         models          (or (:models deps) (get-synthesis-models))
         max-retries     (get-synthesis-retries)
         retry-delay     (get-synthesis-retry-delay-ms)
         attempt-timeout (get-synthesis-timeout-ms)
         attempt         (or (:attempt deps)
                             (if-let [chat (:chat deps)] (fn [b m t] (timed-llm-attempt (fn [b m] (llm-call-result chat b m)) b m t)) timed-llm-attempt))
         up-front        (when (:gate deps) (llm-policy/permit (:gate deps) entries loopback-probe))]
     (if (= :skip (:decision up-front))
       (do (log/info "synthesis skipped: enclave llm policy" (llm-policy/skip-reason up-front))
           {:skipped up-front})
       (loop [remaining-models models
              model-retry-index 0
              attempts 0
              skipped nil]
         (let [now (System/currentTimeMillis)]
           (cond
             (empty? remaining-models)
             (if (and skipped (zero? attempts))
               (do (log/info "synthesis skipped: enclave llm policy" (llm-policy/skip-reason skipped))
                   {:skipped skipped})
               (do (log/warn "synthesis exhausted model fallbacks"
                             {:attempts attempts :models models})
                   nil))

             (>= now deadline)
             (do
               (log/warn "synthesis exceeded total retry budget"
                         {:attempts attempts :models models})
               nil)

             :else
             (let [[provider model :as entry] (first remaining-models)
                   backend (try
                             ((or (:backend-for deps) make-backend) entry)
                             (catch Exception e
                               (log/warn "synthesis backend creation failed"
                                         {:provider provider :model model
                                          :error (ex-message e)})
                               nil))
                   gated   (when backend
                             (if (:gate deps)
                               (permitted-backend deps entries provider backend)
                               {:backend backend}))]
               (if (:skip gated)
                 (recur (next remaining-models) 0 attempts (:skip gated))
                 (let [attempt-no (inc attempts)
                       timeout-ms (min attempt-timeout (max 1 (- deadline now)))
                       result     (if backend
                                    (attempt backend messages timeout-ms)
                                    {:status :failed :reason :backend-unavailable})
                       content    (:content result)
                       success?   (and (= :ok (:status result))
                                       (string? content)
                                       (not (str/blank? content)))
                       provider-failed? (or (nil? backend)
                                            (contains? #{401 402 403} (:http-status result)))
                       retry?     (and (not success?)
                                       (not provider-failed?)
                                       (< model-retry-index max-retries)
                                       (retryable-synthesis-failure? result)
                                       (< (System/currentTimeMillis) deadline))]
                   (if success?
                     {:content content
                      :model model
                      :latency-ms (- (System/currentTimeMillis) started)
                      :attempts attempt-no}
                     (do
                       (log/warn "synthesis attempt failed"
                                 {:provider provider :model model
                                  :attempt attempt-no
                                  :retry-index model-retry-index
                                  :status (:http-status result)
                                  :reason (:reason result)
                                  :retry? retry?})
                       (when retry?
                         (let [delay (min (synthesis-backoff-ms retry-delay model-retry-index)
                                          (max 0 (- deadline (System/currentTimeMillis))))]
                           (when (pos? delay)
                             (Thread/sleep delay))))
                       (if retry?
                         (recur remaining-models (inc model-retry-index) attempt-no skipped)
                         (recur (next-synthesis-models remaining-models provider-failed?)
                                0 attempt-no skipped))))))))))))))

(def ^:private wrap-synthesis-prompt
  "You are a knowledge crystallization agent. Your job is to analyze a coding session and extract genuine insights — not just repeat what happened.

Given the session data below, produce a structured synthesis:

1. **Key Decisions**: What architectural or design decisions were made? Why?
2. **Patterns Observed**: What recurring patterns, approaches, or conventions emerged?
3. **Insights**: What non-obvious things were learned? What surprised you?
4. **Open Questions**: What remains unclear or unresolved? What should the next session investigate?
5. **Connections**: How does this work relate to other parts of the system?

Rules:
- Be specific, not generic. \"Improved code quality\" is useless. \"Discovered that the KG decay timeout of 15s causes silent data loss\" is useful.
- If nothing meaningful happened, say so honestly in one line. Don't manufacture insights.
- Focus on the WHY behind changes, not the WHAT.
- Hivemind Activity shows broadcasts from lings (agents) in the swarm. These are the richest signal — lings reporting their own progress, completions, errors, and blocks. Weigh these heavily.
- KG Connections Made reveal what the agent was linking and reasoning about — semantic relationships (refines, implements, depends-on) are more valuable than co-access edges.
- Kanban Lifecycle shows the full work flow — creation, transitions, velocity. Look for patterns: long doing→done cycles, tasks stuck in review, rapid creation bursts.
- Maximum 350 words. Dense, useful content only.
- Output as plain markdown (no JSON, no code fences around the whole thing).")

(defn- resolve-wrap-entries
  "{:created [entry] :accessed [entry]}: the memory previews a wrap prompt
   carries, resolved from the harvested ids through `deps`' :get-memory-entry
   (default resolve/get-memory-entry)."
  [deps {:keys [memory-ids-created memory-ids-accessed]}]
  (let [get-entry (:get-memory-entry deps)]
    {:created  (resolve-memory-entries get-entry memory-ids-created max-created-memories-in-prompt)
     :accessed (resolve-memory-entries get-entry memory-ids-accessed max-accessed-memories-in-prompt)}))

(defn- build-wrap-prompt
  "Build the full wrap synthesis prompt from harvested session data and the
   resolved memory previews (`resolved`, see resolve-wrap-entries; resolved
   here when omitted). Formatting is delegated to prompt-format."
  ([harvested] (build-wrap-prompt harvested (resolve-wrap-entries nil harvested)))
  ([{:keys [progress-notes completed-tasks git-commits
            memory-ids-created memory-ids-accessed
            session-timing recalls hivemind-messages
            kg-edges-created kanban-movements
            project-id _agent-id coordination-agent-ids]}
    {created-entries :created accessed-entries :accessed}]
   (let [scoped-shouts (pfmt/scope-shouts hivemind-messages project-id coordination-agent-ids)
         created-count (count (or memory-ids-created []))
         accessed-count (count (or memory-ids-accessed []))
         stats-header (pfmt/format-stats-header
                       {:duration (or (:duration-minutes session-timing) 0)
                        :created-count created-count
                        :accessed-count accessed-count
                        :recall-count (count (or recalls {}))
                        :shout-count (count scoped-shouts)
                        :kg-edge-count (count (or (:edges kg-edges-created) []))
                        :kanban-mvs-count (count (or (:movements kanban-movements) []))})
         sections [["Hivemind Activity"              (pfmt/format-shouts scoped-shouts)]
                   ["Knowledge Graph Connections Made" (pfmt/format-kg-edges kg-edges-created)]
                   ["Kanban Lifecycle"                (pfmt/format-kanban-movements kanban-movements)]
                   ["Progress Notes"                 (pfmt/format-progress-notes progress-notes)]
                   ["Completed Tasks"                (pfmt/format-completed-tasks completed-tasks)]
                   ["Git Commits"                    (pfmt/format-git-commits git-commits)]
                   [(str "Memories Created (" created-count " total)")
                    (format-memory-entries created-entries
                                           (str "Memories Created This Session (" created-count " total)"))]
                   [(str "Memories Accessed (" accessed-count " total)")
                    (format-memory-entries accessed-entries
                                           (str "Memories Accessed This Session (" accessed-count " total)"))]]]
     (pfmt/assemble-wrap-prompt wrap-synthesis-prompt stats-header sections))))

;; =============================================================================
;; Catchup Synthesis Prompt
;; =============================================================================

(def ^:private catchup-synthesis-prompt
  "You are a session intelligence agent. Given the current knowledge state of a project, produce a brief situational awareness briefing for the developer starting a new session.

Analyze the provided memories (axioms, decisions, conventions, recent sessions) and produce:

1. **Active Fronts**: What are the 2-3 most active areas of work based on recent sessions?
2. **Tensions & Contradictions**: Any memories that contradict each other or represent unresolved tensions?
3. **Expiring Knowledge**: Anything marked as expiring soon that needs attention or re-evaluation?
4. **Recommended Focus**: Based on the pattern of recent work, what should this session focus on?
5. **Stale Assumptions**: Any axioms or conventions that haven't been verified recently and might be outdated?

Rules:
- Reference specific memory IDs when making claims (e.g. \"Decision [id-xyz] contradicts convention [id-abc]\")
- If the knowledge base is healthy and consistent, say so. Don't invent problems.
- Maximum 250 words. Dense, actionable content only.
- Output as plain markdown.")

(defn format-entry-preview-line
  "Format a memory entry as a bracketed preview line (max 150 chars)."
  [e]
  (let [id (or (:id e) "?")
        content (str (or (:content e) (:preview e) (:P e) ""))
        preview (subs content 0 (min 150 (count content)))]
    (str "- [" id "] " preview)))

(def not-loaded-section
  "What an empty section of the catchup prompt says: the input was not loaded
   into this call, which is different from the knowledge base lacking it."
  (str "(none loaded into this briefing: the catchup query returned nothing here, "
       "or delivery is deferred to ---MEMORY--- piggyback. This is NOT evidence "
       "that the project has none.)"))

(def empty-inputs-rule
  "Rule appended when every section of the catchup prompt is empty."
  (str "\n\nIMPORTANT: every section above is empty because this briefing's inputs "
       "were not loaded (degraded store or piggyback-deferred delivery). Do NOT "
       "describe the knowledge base as empty or new. Say the briefing has no "
       "inputs and recommend re-running catchup once memory is healthy.\n"))

(defn build-catchup-prompt
  "Build catchup synthesis prompt from loaded memories. An empty section reads
   `not-loaded-section`; all sections empty append `empty-inputs-rule`."
  [{:keys [axioms decisions conventions sessions expiring]}]
  (let [format-entries (fn [entries label max-count]
                         (if (seq entries)
                           (str "### " label " (" (count entries) " total, showing " (min max-count (count entries)) ")\n"
                                (->> entries
                                     (take max-count)
                                     (map format-entry-preview-line)
                                     (str/join "\n"))
                                "\n")
                           (str "### " label "\n" not-loaded-section "\n")))]
    (str catchup-synthesis-prompt
         "\n\n---\n\n## Current Knowledge State\n\n"
         (format-entries axioms "Axioms" 10)
         "\n"
         (format-entries decisions "Recent Decisions" 10)
         "\n"
         (format-entries conventions "Active Conventions" 10)
         "\n"
         (format-entries sessions "Recent Sessions" 5)
         "\n"
         (format-entries expiring "Expiring Soon" 10)
         (when (every? empty? [axioms decisions conventions sessions expiring])
           empty-inputs-rule))))

;; =============================================================================
;; Public API
;; =============================================================================

(defn skipped-wrap-entry
  "The wrap entry written when the enclave LLM policy skipped synthesis:
   non-derived facts only (counts and memory ids), no memory text."
  [harvested session-id session-tag-fn]
  (let [ids (fn [xs] (vec (keep #(if (map? %) (:id %) %) xs)))
        created  (ids (:memory-ids-created harvested))
        accessed (ids (:memory-ids-accessed harvested))]
    {:type :note
     :content (str "## Session Summary: " session-id "\n\n"
                   "LLM synthesis skipped: enclave llm policy.\n\n"
                   "- Progress notes: " (count (:progress-notes harvested)) "\n"
                   "- Completed tasks: " (count (:completed-tasks harvested)) "\n"
                   "- Commits: " (count (:git-commits harvested)) "\n"
                   "- Shouts: " (count (:hivemind-messages harvested)) "\n"
                   "- Memories created: " (count created) " " (pr-str created) "\n"
                   "- Memories accessed: " (count accessed) " " (pr-str accessed) "\n")
     :tags [(session-tag-fn) "session-summary" "wrap-generated" "llm-skipped"]
     :duration :short}))

(defn- prompt-entries
  "Every memory preview a prompt carries, plus a caller-only row naming the
   session being wrapped ({:caller-id (:agent-id harvested)}), for the gate:
   the wrap may be requested by another caller than the session's own, and
   the session's shouts, notes and tasks are its text too."
  [harvested resolved]
  (cond-> (vec (concat (:created resolved) (:accessed resolved)))
    (some-> (:agent-id harvested) str not-empty)
    (conj {:caller-id (str (:agent-id harvested))})))

(defn synthesize-wrap
  "Synthesize session data into an intelligent summary using LLM.
   Returns {:type :note :content <synthesis> :tags [...] :duration :short},
   the skipped-wrap-entry when the enclave LLM policy refuses every provider
   for the session or the memories in the prompt (no provider is called),
   or nil if synthesis fails. `deps` as host-synthesis-deps (plus optional
   :claims-fn, run on a bound thread after a synthesis)."
  ([harvested session-id session-tag-fn]
   (synthesize-wrap (host-synthesis-deps) harvested session-id session-tag-fn))
  ([deps harvested session-id session-tag-fn]
   (let [resolved (resolve-wrap-entries deps harvested)
         prompt   (build-wrap-prompt harvested resolved)
         t0       (System/currentTimeMillis)
         result   (run-synthesis deps [{:role "user" :content prompt}] (prompt-entries harvested resolved))
         ms       (- (System/currentTimeMillis) t0)]
     (cond
       (:skipped result)
       (do (log/info "wrap-synthesis: skipped by enclave llm policy")
           (skipped-wrap-entry harvested session-id session-tag-fn))

       (:content result)
       (let [content  (:content result)
             model    (:model result)
             attempts (:attempts result)
             entry    {:type :note
                       :content (str "## Session Synthesis: " session-id "\n\n"
                                     content)
                       :tags [(session-tag-fn) "session-summary" "wrap-generated"
                              "llm-synthesized"]
                       :duration :short
                       :synthesis-meta {:model model
                                        :latency-ms ms
                                        :attempts attempts}}]
         (log/info "wrap-synthesis: completed in" ms "ms,"
                   (count content) "chars from" model
                   "after" attempts "attempt(s)")
         (try
           (when-let [pipeline-fn (or (:claims-fn deps)
                                      (resolve/try-resolve-sym
                                       'hive-knowledge.crystal.claims/extract-and-persist-claims!))]
             (future-call
              (bound-fn []
                (try
                  (pipeline-fn (:content entry)
                               session-id
                               (:project-id harvested))
                  (catch Throwable t
                    (log/warn "claims pipeline failed:" (ex-message t)))))))
           (catch Throwable t
             (log/warn "claims pipeline launch failed:" (ex-message t))))
         entry)

       :else
       (do
         (log/warn "wrap-synthesis: all LLM attempts failed after" ms "ms, falling back")
         nil)))))

(defn synthesize-catchup
  "Synthesize loaded memories into a situational awareness briefing.
   Returns {:synthesis <string> :model <string> :latency-ms <long>},
   {:skipped true} when the enclave LLM policy refuses every provider for
   the session or the loaded memories (no provider is called), or nil if
   synthesis fails."
  ([memory-state] (synthesize-catchup (host-synthesis-deps) memory-state))
  ([deps memory-state]
   (let [prompt  (build-catchup-prompt memory-state)
         entries (vec (mapcat #(get memory-state %) [:axioms :decisions :conventions :sessions :expiring]))
         t0      (System/currentTimeMillis)
         result  (run-synthesis deps [{:role "user" :content prompt}] entries)
         ms      (- (System/currentTimeMillis) t0)]
     (cond
       (:skipped result)
       (do (log/info "catchup-synthesis: skipped by enclave llm policy")
           {:skipped true})

       (:content result)
       (do
         (log/info "catchup-synthesis: completed in" ms "ms,"
                   (count (:content result)) "chars from" (:model result)
                   "after" (:attempts result) "attempt(s)")
         {:synthesis (:content result)
          :model (:model result)
          :latency-ms ms
          :attempts (:attempts result)})

       :else
       (do
         (log/warn "catchup-synthesis: all LLM attempts failed after" ms "ms")
         nil)))))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> provider-model [:=> [:cat [:maybe :keyword] :any] ls/ModelEntry])

(m/=> format-memory-entry-line [:=> [:cat ls/MemoryPreview] :string])

(m/=> backend-for
      [:function
       [:=> [:cat :any] :any]
       [:=> [:cat [:maybe [:or :keyword :string]] :any] :any]])

(m/=> primary-model [:=> [:cat] [:maybe :string]])

(m/=> resolve-provider-model [:=> [:cat [:maybe :string]] [:tuple [:maybe :keyword] [:maybe :string]]])

(m/=> host-synthesis-deps [:=> [:cat] ls/HostSynthesisDeps])

(m/=> next-synthesis-models
      [:=> [:cat ls/ModelChain :any] [:maybe [:sequential ls/ModelEntry]]])

(m/=> run-synthesis
      [:function
       [:=> [:cat [:maybe [:sequential ls/Message]]] ls/SynthesisResult]
       [:=> [:cat ls/SynthesisDeps [:maybe [:sequential ls/Message]] [:maybe [:sequential :map]]]
        ls/SynthesisResult]])

(m/=> format-entry-preview-line [:=> [:cat ls/MemoryPreview] :string])

(m/=> build-catchup-prompt [:=> [:cat ls/CatchupState] [:string {:min 1}]])

(m/=> skipped-wrap-entry [:=> [:cat ls/WrapHarvest :any ifn?] ls/MemoryNote])

(m/=> synthesize-wrap
      [:function
       [:=> [:cat ls/WrapHarvest :any ifn?] [:maybe ls/WrapNote]]
       [:=> [:cat ls/SynthesisDeps ls/WrapHarvest :any ifn?] [:maybe ls/WrapNote]]])

(m/=> synthesize-catchup
      [:function
       [:=> [:cat ls/CatchupState] ls/CatchupResult]
       [:=> [:cat ls/SynthesisDeps ls/CatchupState] ls/CatchupResult]])
