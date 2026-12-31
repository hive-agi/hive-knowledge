;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.activation.block
  "The FRONTIER block, owned end to end by this addon.

   ## Why it moved here

   It was first landed with the host holding half of it: a `:frontier` key on
   the activation provider's answer, a proposal sanitizer in
   `hive-mcp.channel.activation`, and a dedicated clause in the middleware.
   Adding a SECOND block would have meant editing hive-mcp again, which is the
   thing the addon boundary exists to prevent. config.edn already shows the
   right shape elsewhere: a memory store is `{:milvus {:addon :hive-milvus}}`
   and core knows no backend.

   So the host now renders whatever is registered under `:block/*` and names
   none of it, and everything frontier-shaped, the WIRE SHAPE included, lives
   here.

   ## The handoff, and what happens if it is ever reordered

   `engine/activate` runs ONCE per tool call, from the `:memory/activation`
   provider, and produces pins and proposals together. Recomputing them in the
   block emitter would run the whole spread twice. So the provider stashes the
   proposals per caller and this emitter drains them, one shot, the same shape
   `catchup.piggyback` uses.

   That makes the two seams ordered: the provider must run before the emitter
   in a request. It does today (`drain-ctx` precedes `blocks/render` in
   `wrap-handler-piggybacks`). If that ever flips, the stash is simply empty
   and the block arrives on the NEXT call instead: one turn late, never wrong.
   Degrading to late rather than to garbage is why this is a stash and not a
   promise.

   Bounded: 200 callers, 10 minute TTL, LRU. A caller that never comes back
   cannot pin proposals in memory."
  (:require [clojure.string :as str]
            [hive-dsl.bounded-atom :refer [bounded-atom bput! bget bclear!
                                           register-sweepable!]]
            [taoensso.timbre :as log]
            [malli.core :as m]))

(def extension-key
  "Block key this addon registers under. The host uppercases the NAME to make
   the tag, so this renders as `---FRONTIER---`."
  :block/frontier)

(def max-proposals
  "Proposals one response may carry. A sidebar; a long one stops being read and
   starts costing what it was built to save."
  4)

(defonce ^{:doc "Caller id -> proposals awaiting their block."}
  stash
  (bounded-atom {:max-entries 200
                 :ttl-ms 600000
                 :eviction-policy :lru}))
(register-sweepable! stash :activation-frontier-stash)

(defn- name-str
  "Keyword, symbol or non-blank string to a plain string; nil otherwise."
  [x]
  (cond
    (string? x) (not-empty x)
    (or (keyword? x) (symbol? x)) (name x)
    :else nil))

(defn wire-proposal
  "One proposal in the shape that reaches the agent, or nil.

   Drops any row without a string id AND a title: a proposal invites the agent
   to spend a fetch, and an id with nothing to judge it by spends context to
   say nothing. Keeps ONLY id/title/T/via, which is also what keeps `:access`
   (the telemetry baseline, carried internally) off the wire."
  [p]
  (when (map? p)
    (let [id (name-str (:id p))
          title (name-str (:title p))]
      (when (and id title)
        (cond-> {:id id :title title}
          (name-str (:T p)) (assoc :T (name-str (:T p)))
          (name-str (:via p)) (assoc :via (name-str (:via p))))))))

(defn put!
  "Stash `proposals` for `caller-id`, to ride the next block render. Returns
   nil. Called by the activation provider, which already computed them."
  [caller-id proposals]
  (when (and caller-id (seq proposals))
    (bput! stash caller-id (vec proposals)))
  nil)

(defn drain!
  "Take and clear the proposals stashed for `caller-id`. One shot: a block is
   offered once, and a caller that gets no new proposals gets no block rather
   than the previous one again."
  [caller-id]
  (when-let [ps (and caller-id (bget stash caller-id))]
    (bput! stash caller-id nil)
    ps))

(defn emitter
  "Registered `:block/frontier` emitter: request ctx -> body, or nil.

   Returns the wire-shaped proposal vector, which the host `pr-str`s into the
   block. nil when this caller has nothing stashed, which is the common case
   and must cost one map lookup."
  [{:keys [caller-id]}]
  (try
    (let [rows (into [] (comp (keep wire-proposal) (take max-proposals))
                     (drain! caller-id))]
      (when (seq rows) rows))
    (catch Throwable t
      (log/debug t "activation/block: emitter failed; no frontier this call")
      nil)))

(defn reset!
  "Forget every caller's stashed proposals. For testing."
  []
  (bclear! stash))

;; =============================================================================
;; Contracts
;; =============================================================================

(def WireProposal
  "A proposal as it reaches the agent: exactly id/title/T/via, all strings."
  [:map {:closed true}
   [:id :string]
   [:title :string]
   [:T {:optional true} :string]
   [:via {:optional true} :string]])

(m/=> wire-proposal [:=> [:cat :any] [:maybe WireProposal]])
(m/=> put! [:=> [:cat :any [:maybe [:sequential :any]]] :nil])
(m/=> drain! [:=> [:cat :any] [:maybe [:vector :any]]])
(m/=> emitter [:=> [:cat [:maybe :map]] [:maybe [:vector WireProposal]]])
(m/=> reset! [:=> [:cat] :nil])
