;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.activation.telemetry
  "Did an offered memory actually get READ? The conversion ledger.

   ## Why this is the measurement that matters

   A frontier proposal is a claim that an entry is worth the agent's attention.
   Counting how many proposals were EMITTED measures nothing about that claim:
   a channel that emits four irrelevant pointers on every call is maximally
   busy and worthless. The only direct evidence that progressive activation
   works rather than merely runs is CONVERSION, i.e. an id that was offered and
   subsequently fetched.

   Low conversion is not one finding but three, and they take different fixes:
   the ring is irrelevant (tune the spread), the titles are uninformative (tune
   `title-of` or the entries' first lines), or the agent never had a reason
   (the rule fired on the wrong cue). The report separates what it can.

   ## How the baseline is obtained without a second read

   Conversion needs the access count as it stood WHEN THE OFFER WAS MADE.
   Reading it at offer time would be a store hit per proposal on a path that
   runs on every tool call. It is free instead: `frontier/proposal` already
   reads each candidate through `IEntryPreview`, so the count rides back on
   that same read and is recorded here. The host's `sane-proposal` keeps only
   id/title/T/via, so `:access` never reaches the wire.

   Re-reading at REPORT time is the only IO in this namespace, and reports are
   asked for by a human, not by the drain.

   ## What a converted id looks like

     access-count now  >  access-at-first-offer

   `memory get` and `batch-get` bump the stored access count, so a fetch of an
   offered id shows up here with no plumbing between the two. The measure is
   conservative in one direction worth naming: an entry the agent read for some
   OTHER reason also counts, so conversion is an upper bound on the frontier's
   own causal contribution.

   Bounded: 4000 ids, 12h TTL, LRU, the same shape as the drain ledger."
  (:refer-clojure :exclude [reset!])
  (:require [hive-dsl.bounded-atom :refer [bounded-atom bput! bget bclear!
                                           register-sweepable!]]
            [hive-spi.memory.ports :as ports]
            [hive-spi.memory.registry :as mp]
            [taoensso.timbre :as log]
            [malli.core :as m]))

(defonce ^{:doc "Map of memory entry id -> {:offers :first-turn :callers
                 :access-at-first-offer}."}
  ledger
  (bounded-atom {:max-entries 4000
                 :ttl-ms 43200000
                 :eviction-policy :lru}))
(register-sweepable! ledger :activation-telemetry)

(defn record-offers!
  "Fold one activation's proposals into the ledger. Returns nil.

   `proposals` are the pre-wire rows, so each may carry `:access`, the entry's
   stored access count as read while previewing it. The FIRST offer's count is
   kept and later offers never overwrite it: the baseline has to predate every
   offer of that id, or a re-offer would silently reset the very thing
   conversion is measured against.

   Pure in-memory accumulation. No store read."
  [caller turn proposals]
  (run! (fn [{:keys [id access]}]
          (when id
            (let [prior (bget ledger id)]
              (bput! ledger id
                     (-> (or prior {:offers 0 :callers #{}})
                         (update :offers inc)
                         (update :callers conj caller)
                         (update :first-turn #(or % turn))
                         (update :access-at-first-offer
                                 #(if (nil? %) access %)))))))
        proposals)
  nil)

(defn snapshot
  "Ledger as a plain map of id -> row."
  []
  (reduce-kv (fn [m id entry] (assoc m id (:data entry))) {} @(:atom ledger)))

(defn reset!
  "Clear the ledger. For testing and for starting a fresh measurement window."
  []
  (bclear! ledger))

(defn store-access-lookup
  "Store-backed `lookup` for the report: id -> access count, or nil.

   Returns a fn yielding nil for every id when no store is configured, so an
   unmeasurable report reads as unknown rather than as zero conversion. Never
   throws."
  []
  (if-not (mp/store-set?)
    (constantly nil)
    (let [store (mp/get-store)]
      (fn [id]
        (try
          (some-> (ports/get-entry store id) :access-count)
          (catch Throwable t
            (log/debug t "activation/telemetry: lookup failed for" id)
            nil))))))

(defn conversion-report
  "One row per offered id, joined against `lookup`, unconverted first.

   Row keys: :id :offers :first-turn :callers :access-at-first-offer
   :access-now :converted? :unknown?.

   `:converted?` is `access-now > access-at-first-offer`. `:unknown?` marks a
   row the store could not answer for, or one offered before the baseline was
   being captured: those are reported separately rather than counted as
   failures, because \"I could not look\" is not \"nothing to find\".

   Pure given `lookup`."
  [lookup]
  (->> (snapshot)
       (map (fn [[id {:keys [offers first-turn callers access-at-first-offer]}]]
              (let [now (lookup id)
                    unknown? (or (nil? now) (nil? access-at-first-offer))]
                {:id id
                 :offers (or offers 0)
                 :first-turn first-turn
                 :callers (count (or callers #{}))
                 :access-at-first-offer access-at-first-offer
                 :access-now now
                 :unknown? unknown?
                 :converted? (boolean (and (not unknown?)
                                           (> now access-at-first-offer)))})))
       (sort-by (juxt :converted? (comp - :offers) :id))
       vec))

(defn summary
  "Conversion rate over the ledger.

   `:rate` is converted over MEASURABLE rows, not over all rows, and `:unknown`
   is reported beside it: a rate computed over rows the store could not answer
   for would read as a verdict on the frontier when it is a verdict on the
   store. nil rate when nothing is measurable."
  [lookup]
  (let [rows (conversion-report lookup)
        measurable (remove :unknown? rows)
        converted (filter :converted? measurable)
        n (count measurable)]
    {:offered-ids (count rows)
     :measurable n
     :unknown (- (count rows) n)
     :converted (count converted)
     :total-offers (reduce + 0 (map :offers rows))
     :rate (when (pos? n) (double (/ (count converted) n)))}))

;; =============================================================================
;; Contracts
;; =============================================================================

(def LedgerRow
  [:map
   [:offers pos-int?]
   [:callers [:set :any]]
   [:first-turn :any]
   [:access-at-first-offer [:maybe :int]]])

(def ReportRow
  [:map
   [:id :any]
   [:offers [:int {:min 0}]]
   [:first-turn :any]
   [:callers [:int {:min 0}]]
   [:access-at-first-offer [:maybe :int]]
   [:access-now [:maybe :int]]
   [:unknown? :boolean]
   [:converted? :boolean]])

(def AccessLookup
  "id -> stored access count, or nil when unknown."
  [:=> [:cat :any] [:maybe :int]])

;; elements may be nil or id-less: both are skipped (telemetry-test pins it)
(m/=> record-offers! [:=> [:cat :any :any [:maybe [:sequential [:maybe [:map [:id {:optional true} :any] [:access {:optional true} [:maybe :int]]]]]]] :nil])
(m/=> snapshot [:=> [:cat] [:map-of :any LedgerRow]])
(m/=> reset! [:=> [:cat] :nil])
(m/=> store-access-lookup [:=> [:cat] AccessLookup])
(m/=> conversion-report [:=> [:cat AccessLookup] [:vector ReportRow]])
(m/=> summary
      [:=> [:cat AccessLookup]
       [:map
        [:offered-ids [:int {:min 0}]]
        [:measurable [:int {:min 0}]]
        [:unknown [:int {:min 0}]]
        [:converted [:int {:min 0}]]
        [:total-offers [:int {:min 0}]]
        [:rate [:maybe [:double {:min 0.0 :max 1.0}]]]]])
