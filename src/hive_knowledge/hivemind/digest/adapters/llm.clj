(ns hive-knowledge.hivemind.digest.adapters.llm
  "Adapter layer: the cheap-model digester and where it comes from.

   `LLMDigester` implements ports/ITerminalDigester over an LLM backend.
   `CachedDigesterSource` implements ports/IDigesterSource: it builds one
   digester per [model backend] through the same factory crystal synthesis
   uses (hive-knowledge.crystal.synthesis/backend-for), caches it, and
   remembers a failed build for a while so no job is scheduled for a backend
   that cannot be built. Its cache lives in the instance, not in a global.

   No load-time require of any host namespace: the model call goes through
   the soft-resolved LLMBackend `chat` (hive-knowledge.host.llm)."
  (:require [clojure.string :as str]
            [hive-knowledge.crystal.synthesis :as synthesis]
            [hive-knowledge.hivemind.digest.ports :as ports]
            [hive-knowledge.host.llm :as llm]
            [malli.core :as m]
            [taoensso.timbre :as log]
            [hive-knowledge.host.cloak :as llm-policy]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn prompt-messages
  "Chat messages asking for a <= max-words summary of a ling's terminal report."
  [agent-id texts max-words]
  [{:role "system"
    :content (str "You summarise a worker agent's terminal report for its coordinator "
                  "in at most " max-words " words. Keep the concrete facts: file paths, "
                  "branch, commit sha, counts (tests, failures, files), and blockers. "
                  "For an error give the exception class, status and one line. "
                  "No preamble, no advice, no markdown headings.")}
   {:role "user"
    :content (str "Agent " agent-id " report, oldest message first:\n\n"
                  (str/join "\n---\n" texts))}])

(m/=> prompt-messages [:=> [:cat :any [:sequential :any] :int]
                       [:vector [:map [:role :string] [:content :string]]]])

(defn- text-reply
  "Trimmed content of a :text chat reply, or nil for anything else (a tool
   call, an empty reply, a host-absent Result)."
  [reply]
  (let [{:keys [type content]} (when (map? reply) reply)]
    (when (and (= :text type) (string? content) (not (str/blank? content)))
      (str/trim content))))

(defrecord LLMDigester [backend chat-fn]
  ports/ITerminalDigester
  (digest-terminal [_ agent-id texts max-words]
    ;; agent-id is the hivemind row's bare slave id (`ling-1`), while enclave
    ;; bindings are keyed by the full caller id (`ling-1:7`). The digest has
    ;; no instance to add, so the gate resolves it: a bare spawned-agent id
    ;; stands for every bound `<id>:<instance>` (enclave-llm/caller-ids-for).
    (if-not (llm-policy/allowed? (llm-policy/current-gate) [{:caller-id (some-> agent-id str)}]
                                 (llm-policy/provider-of nil backend))
      (do (log/info "hivemind digest: skipped by enclave llm policy")
          nil)
      (text-reply ((or chat-fn llm/chat) backend
                                          (prompt-messages agent-id texts max-words)
                                          nil)))))

(defn llm-digester
  "LLMDigester over `backend`, calling `chat-fn` (default: the host's
   soft-resolved LLMBackend chat)."
  ([backend] (llm-digester backend nil))
  ([backend chat-fn] (->LLMDigester backend chat-fn)))

(m/=> llm-digester [:function
                    [:=> [:cat :any] :map]
                    [:=> [:cat :any [:maybe ifn?]] :map]])

(defn resolve-model
  "The model a digest config names: its :model, else the synthesis chain's
   primary model ([:models :synthesis])."
  [{:keys [model]}]
  (or (some-> model str not-empty) (synthesis/primary-model)))

(m/=> resolve-model [:=> [:cat [:maybe :map]] :string])

(def failed-build-ttl-ms
  "How long a failed backend build is remembered. Within it the build is not
   retried and `available?` is false."
  60000)

(defn- cache-key [cfg] [(resolve-model cfg) (:backend cfg)])

(defn- failed-recently? [failed clock k]
  (when-let [at (get @failed k)]
    (< (- (ports/now-ms clock) at) failed-build-ttl-ms)))

(defn- build [backend-for [model btype]]
  (try
    (some-> (if btype (backend-for btype model) (backend-for model))
            llm-digester)
    (catch Throwable t
      (log/warn "hivemind digest: model backend unavailable:" (ex-message t))
      nil)))

(defrecord CachedDigesterSource [backend-for clock built failed]
  ports/IDigesterSource
  (digester-for [_ cfg]
    (try
      (let [k (cache-key cfg)
            [cached-k cached] @built]
        (cond
          (= cached-k k) cached
          (failed-recently? failed clock k) nil
          :else (let [d (build backend-for k)]
                  (if d
                    (do (reset! built [k d]) (swap! failed dissoc k))
                    (do (log/debug "hivemind digest: no backend for" k)
                        (swap! failed assoc k (ports/now-ms clock))))
                  d)))
      (catch Throwable t
        (log/warn "hivemind digest: model backend unavailable:" (ex-message t))
        nil)))
  (available? [_ cfg]
    (try
      (not (failed-recently? failed clock (cache-key cfg)))
      (catch Throwable unresolvable-config
        ;; Optimistic: a job scheduled on a bad guess costs one failed build,
        ;; which digester-for then records.
        (log/debug "hivemind digest: availability unknown, assuming yes:"
                   (ex-message unresolvable-config))
        true))))

(defn digester-source
  "A CachedDigesterSource. `backend-for` is (fn ([model]) ([btype model]))
   and defaults to crystal synthesis's factory; `clock` is a ports/IClock."
  ([clock] (digester-source clock synthesis/backend-for))
  ([clock backend-for]
   (->CachedDigesterSource backend-for clock (atom nil) (atom {}))))

(m/=> digester-source [:function
                       [:=> [:cat :any] :map]
                       [:=> [:cat :any ifn?] :map]])
