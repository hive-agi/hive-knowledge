;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.agent.loop-context
  "IContextStrategy — pluggable context compression for IAgenticLoop.

   Defines a protocol for context preparation and crystallization between
   agentic loop turns. TransparentAgenticLoop checks for this extension
   and uses it if available, otherwise falls back to the existing
   KG-Compression FSM in hive-agent.

   Registered as :ctx/kg-compress extension via hive-knowledge init.

   Implementations:
   - KGCompressStrategy: wraps hive-agent.compression.fsm (default)
   - Future: LLM-based summarization, RAG-based retrieval, etc."
  (:require [hive-dsl.result :refer [rescue]]
            [malli.core :as m]))

;; =============================================================================
;; IContextStrategy Protocol
;; =============================================================================

(defprotocol IContextStrategy
  "Pluggable context compression strategy for agentic loops.

   Called between turns to manage context window size while preserving
   important information in the Knowledge Graph."

  (prepare-context [this round-state kg-store]
    "Prepare context for the next turn (micro-catchup).
     Reconstructs relevant context from KG within token budget.

     Arguments:
       round-state — {:turn N :task str :messages [...] :token-budget N}
       kg-store    — per-agent KG store atom

     Returns: {:messages [...] :tokens-used N}")

  (crystallize-round [this round-state kg-store]
    "Crystallize the completed round into KG (micro-wrap).
     Extracts findings from the turn and stores them as KG nodes.

     Arguments:
       round-state — {:turn N :response map :tool-results [...] :messages [...]}
       kg-store    — per-agent KG store atom

     Returns: {:nodes-created N :edges-created N}")

  (estimate-tokens [this context]
    "Estimate token count for a context payload.
     Used for budget checking before LLM calls.

     Arguments:
       context — string or message vector

     Returns: integer token estimate"))

;; =============================================================================
;; Default KG-Compression Strategy
;; =============================================================================

(defn make-kg-compress-strategy
  "Create a KGCompressStrategy that delegates to hive-agent's compression FSM.

   This is the default strategy — wraps the existing compression/compress-turn
   function from hive-agent without adding new logic.

   Options:
     :token-budget — target token budget for reconstruction (default: 6000)"
  ([] (make-kg-compress-strategy {}))
  ([{:keys [token-budget] :or {token-budget 6000}}]
   (reify IContextStrategy
     (prepare-context [_ round-state kg-store]
       ;; Delegate to compression FSM via requiring-resolve (optional dep)
       (if-let [reconstruct-fn (rescue nil
                                 (requiring-resolve 'hive-agent.kg.reconstructor/reconstruct-context))]
         ;; reconstruct-context returns a VECTOR of messages, not a map.
         ;; Previous code did (:messages result) on the vector → nil → dropped messages.
         (let [result (reconstruct-fn kg-store
                                      {:task         (:task round-state)
                                       :token-budget (or (:token-budget round-state) token-budget)})]
           {:messages    (if (vector? result) result (:messages result))
            :tokens-used (if (map? result) (:tokens-used result 0) 0)})
         ;; Fallback: return existing messages unchanged
         {:messages    (:messages round-state)
          :tokens-used 0}))

     (crystallize-round [_ round-state kg-store]
       ;; Delegate to compression FSM
       (if-let [compress-fn (rescue nil
                              (requiring-resolve 'hive-agent.compression.fsm/compress-turn))]
         ;; Guard: (:response round-state) must be a map, not a messages vector.
         ;; If it's a vector (e.g. [{:role "assistant" ...}]), extract the
         ;; assistant message map — keyword access on vectors silently returns nil,
         ;; causing extract-turn to produce zero nodes (the "drops messages" bug).
         (let [response (let [r (:response round-state)]
                          (if (vector? r)
                            (first (filter #(= "assistant" (:role %)) r))
                            r))
               result (compress-fn kg-store
                                   (:turn round-state)
                                   response
                                   (:tool-results round-state)
                                   {:task           (:task round-state)
                                    :preset-content (:preset-content round-state)
                                    :token-budget   token-budget
                                    :raw-messages   (:messages round-state)})]
           {:nodes-created (:node-count result 0)
            :edges-created 0})
         {:nodes-created 0 :edges-created 0}))

     (estimate-tokens [_ context]
       ;; Delegate to context/estimate-tokens if available
       (if-let [est-fn (rescue nil
                         (requiring-resolve 'hive-agent.context.core/estimate-tokens))]
         (if (string? context)
           (est-fn context)
           (->> context
                (map :content)
                (map str)
                (map est-fn)
                (reduce +)))
         ;; Rough estimate: ~4 chars per token
         (let [s (if (string? context)
                   context
                   (apply str (map :content context)))]
           (int (/ (count s) 4))))))))

;; =============================================================================
;; Predicates
;; =============================================================================

(defn context-strategy?
  "Check if object implements IContextStrategy."
  [x]
  (satisfies? IContextStrategy x))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ContextStrategy
  "Anything implementing IContextStrategy."
  [:fn {:gen/fmap (fn [_] (make-kg-compress-strategy)) :gen/schema :nil} context-strategy?])

(m/=> make-kg-compress-strategy
      [:function
       [:=> [:cat] ContextStrategy]
       [:=> [:cat [:maybe [:map [:token-budget {:optional true} :int]]]] ContextStrategy]])
(m/=> context-strategy? [:=> [:cat :any] :boolean])
