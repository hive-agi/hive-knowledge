;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.activation.frontier
  "The ring just outside what was pinned, offered as headlines rather than
   bodies.

   ## The problem this exists for

   Delivery used to be all-or-nothing. An entry either rode the drain as its
   whole `:C` (axiom bodies here run 2000-5000 chars, and the batch budget is
   12000) or it was invisible. So the choice at activation time was to spend
   thousands of characters on a guess, or to spend nothing and let the agent
   never learn the entry existed.

   A proposal is the third option and costs about 130 characters: an id, a
   type, a trimmed first line, and the relation that reached it. The agent
   reads four of those for the price of a twentieth of one axiom, and fetches
   the one that matters with `memory get`. Progressive, and selective by the
   only party that knows what the task needs.

   ## Why it compounds

   A fetched id is a `memory get`, which is a tool call, whose args
   `task-signal` harvests into cues. So deepening feeds the next turn's
   activation: what the agent chose to read becomes what the next spread starts
   from. The loop closes without anything having to model the agent's intent.

   ## Damping

   An id is proposed to a caller ONCE. Re-offering an entry the agent declined
   is how a suggestion channel turns into noise the agent learns to skip, so
   the engine records every offered id and `unseen` subtracts it. Pinned ids
   are subtracted too: proposing what is already riding the same response in
   full is pure waste.

   Pure apart from `IEntryPreview`, which is a port for exactly that reason."
  (:require [clojure.string :as str]
            [hive-knowledge.graph.navigate.lookup :as lookup]
            [taoensso.timbre :as log]
            [malli.core :as m]))

(def max-proposals
  "Proposals one activation may offer. Small on purpose: this is a sidebar, and
   a long one stops being read."
  4)

(def max-title-chars
  "Characters of an entry's first line a proposal carries."
  90)

(defprotocol IEntryPreview
  "Port: the little that a proposal needs to know about an entry.

   Separate from the memory store port because a proposal must NEVER pull a
   body: this namespace exists to avoid exactly that fetch, and depending on
   the full store would make it one keyword away."
  (-preview [this id] "{:type :title} for `id`, or nil when unknown."))

(defn title-of
  "The first non-blank line of `text`, stripped of leading markdown heading
   marks and trimmed to `max-title-chars`. Returns nil for nothing usable."
  [text]
  (some->> (str text)
           str/split-lines
           (map str/trim)
           (remove str/blank?)
           first
           (#(str/replace % #"^#+\s*" ""))
           (#(if (> (count %) max-title-chars)
               (str (subs % 0 max-title-chars) "...")
               %))
           not-empty))

(defrecord LookupEntryPreview []
  IEntryPreview
  (-preview [_ id]
    (try
      (when-let [e (lookup/get-entry id)]
        {:type (:type e)
         :title (title-of (or (:content e) (:preview e)))
         :access-count (:access-count e)})
      (catch Throwable t
        (log/debug t "activation/frontier: no preview for" id)
        nil))))

(def ^:dynamic *entry-preview*
  "The IEntryPreview proposals resolve through, read at CALL time."
  (->LookupEntryPreview))

(defn unseen
  "`candidates` (ring entries) minus everything this caller has already been
   given or offered. Order is preserved, so the ring's ranking survives."
  [candidates {:keys [pinned offered] :or {pinned #{} offered #{}}}]
  (into []
        (remove (fn [{:keys [id]}]
                  (or (contains? pinned id) (contains? offered id))))
        candidates))

(defn proposal
  "One ring entry rendered as a proposal, or nil when the entry cannot be
   previewed.

   nil rather than a partial row on purpose: an id with no title is a string of
   digits the agent has no basis to choose, so offering it spends context to
   say nothing.

   `:access` is the entry's stored access count AT OFFER TIME, carried for
   `activation.telemetry` to use as the conversion baseline. It rides back on
   the preview read that already happened, so measuring conversion costs no
   extra store hit on a path that runs every tool call. The host's
   `sane-proposal` keeps only id/title/T/via, so it never reaches the wire.

   The catch is here, at the call site of the port, rather than only inside
   `LookupEntryPreview`. `IEntryPreview` is an open extension point, so the
   claim \"a frontier that cannot look costs the proposals and nothing else\"
   has to hold for an implementation this namespace did not write."
  [{:keys [id via]}]
  (try
    (when-let [{:keys [type title access-count]} (-preview *entry-preview* id)]
      (when title
        (cond-> {:id id :title title}
          type (assoc :T type)
          via  (assoc :via via)
          (some? access-count) (assoc :access access-count))))
    (catch Throwable t
      (log/debug t "activation/frontier: no preview for" id)
      nil)))

(defn propose
  "At most `limit` proposals from ranked ring entries `candidates`, excluding
   what `seen` says this caller already has.

   `seen` is `{:pinned #{id} :offered #{id}}`. Returns [] rather than nil so a
   caller can `seq` it without a nil check."
  ([candidates seen] (propose candidates seen max-proposals))
  ([candidates seen limit]
   (into []
         (comp (keep proposal) (take limit))
         (unseen candidates seen))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def RingEntry
  "A ranked ring entry handed to `propose`: an id and the relation that
   reached it. Open: the spread also carries :score."
  [:map [:id :any] [:via {:optional true} :any]])

(def Seen
  "What a caller already holds: pinned ids and offered ids."
  [:map
   [:pinned {:optional true} [:maybe [:set :any]]]
   [:offered {:optional true} [:maybe [:set :any]]]])

(def Proposal
  "A pre-wire proposal. :access is the telemetry baseline, never on the wire."
  [:map
   [:id :any]
   [:title :string]
   [:T {:optional true} :any]
   [:via {:optional true} :any]
   [:access {:optional true} :any]])

(m/=> title-of [:=> [:cat :any] [:maybe :string]])
(m/=> unseen [:=> [:cat [:sequential RingEntry] Seen] [:vector RingEntry]])
(m/=> proposal [:=> [:cat RingEntry] [:maybe Proposal]])
(m/=> propose
      [:function
       [:=> [:cat [:sequential RingEntry] Seen] [:vector Proposal]]
       [:=> [:cat [:sequential RingEntry] Seen [:int {:min 0}]] [:vector Proposal]]])
