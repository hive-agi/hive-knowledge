;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.catchup.reconciliation
  "SAA-reconcile pure pass — classify catchup claims against world state.

   Companion to design an earlier design decision (catchup
   blocker-state reconciliation) and claim schema 20260429185822-40cdfeea.

   Given a vector of `:claim/...` maps plus a map of injected
   state-source fns (DIP), partitions claims into four buckets:

     :active   — referent still pending, no contradicting evidence
     :resolved — referent :done, fix-commit landed, or superseding edge
     :stale    — referent vanished (kanban purged, file deleted)
     :unknown  — no machine-checkable ref, or evidence ambiguous

   Pure: no I/O, no globals, no side effects. All effects live behind
   the injected state-source fns. The hosting facade
   (hive-knowledge.catchup.enrichment) supplies boundary-only wrappers."
  (:require [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [malli.core :as m]))

;; =============================================================================
;; State-source contract (DIP)
;; =============================================================================
;;
;; state-sources :: map of fn entries. Each fn MUST be deterministic-on-input
;; for the duration of a single reconcile-claims call (the caller is expected
;; to memoize / batch as needed). Any throwing fn is treated as
;; ::error → :unknown bucket.
;;
;; :kanban-status-fn  (fn [task-id] -> #{:todo :doing :review :done}|nil)
;;   nil ⇒ task vanished from board (→ :stale).
;;
;; :git-log-since-fn  (fn [{:keys [path hash since-ms]}]
;;                     -> [{:hash :message :files :ts-ms} ...])
;;   Empty vector ⇒ no relevant commits since wrap.
;;
;; :kg-traverse-fn    (fn [{:keys [start-node relations direction]}]
;;                     -> [{:to ... :relation ...} ...])
;;   Used to detect outgoing :supersedes for decision-claims.
;;
;; :carto-defn-fn     (fn [{:keys [path line]}] -> map|nil)
;;   nil ⇒ defn no longer exists at given anchor (→ :stale for bug-on-file).
;;
;; :memory-query-fn   (fn [{:keys [tags type since-ms]}]
;;                     -> [{:id ... :tags ... :content ...} ...])
;;   Non-empty result tagged with claim-tags ∪ #{"resolved"} ⇒ resolved.

;; =============================================================================
;; Helpers (pure)
;; =============================================================================

(defn- safe-call
  "Apply f to args. Returns ::error on exception or non-callable f."
  [f & args]
  (if (ifn? f)
    (rescue ::error
      (apply f args))
    ::error))

(defn- ref-kind [claim] (get-in claim [:claim/ref :kind]))

(defn- ref-id
  "Best-effort identifier for the claim's referent — kanban id, commit hash,
   file path, memory-id, or decision-id."
  [claim]
  (let [r (:claim/ref claim)]
    (or (:id r) (:hash r) (:path r) (:memory-id r) (:decision-id r))))

(defn- ref-line [claim] (get-in claim [:claim/ref :line]))

(defn- claim-since-ms
  "Wrap-anchored lower bound for time-windowed checks. Falls back to 0
   so callers can pass `:claim/wrap-ms` opportunistically."
  [claim]
  (or (:claim/wrap-ms claim) 0))

(defn- claim-tags
  "Tags suitable for cross-referencing memory entries that 'answer' the
   claim. Combines :claim/tags with section + type hints."
  [claim]
  (cond-> #{}
    (:claim/section claim) (conj (name (:claim/section claim)))
    (:claim/type claim)    (conj (name (:claim/type claim)))
    (seq (:claim/tags claim))
    (into (map #(if (keyword? %) (name %) (str %))) (:claim/tags claim))))

(def ^:private fix-commit-pattern
  "Conservative regex for commit messages that look like a bug fix."
  #"(?i)\bfix(?:e[ds])?\b")

(defn- str-blank? [s] (or (nil? s) (and (string? s) (str/blank? s))))

(def ^:private commit-stopwords
  "Tokens stripped before discriminator matching — too generic to bind a
   commit message to a particular claim."
  #{"the" "a" "an" "and" "or" "but" "to" "for" "of" "in" "on" "at" "by"
    "with" "from" "is" "are" "was" "were" "be" "been" "this" "that"
    "fix" "fixed" "fixes" "fixing" "bug" "bugs" "issue" "issues"
    "merge" "pull" "request" "pr" "ref" "refs" "see" "via"})

(defn- significant-terms
  "Lowercased ≥3-char tokens minus stopwords. Returns a set."
  [s]
  (when s
    (->> (str/split (str/lower-case s) #"[^a-z0-9_-]+")
         (remove str/blank?)
         (filter #(>= (count %) 3))
         (remove commit-stopwords)
         set)))

(defn- commit-message-resolves-claim?
  "True iff commit message has a fix-verb AND shares ≥1 significant term
   with the claim's :claim/title (or :claim/evidence as fallback).

   Why: the bare fix-verb regex matched any commit with 'fix' touching
   the file — false :resolved buckets when an unrelated fix landed.
   The discriminator forces the commit to mention something specific
   to the claim."
  [commit claim]
  (let [msg          (str (:message commit))
        claim-text   (or (:claim/title claim) (:claim/evidence claim) "")
        claim-terms  (significant-terms claim-text)
        msg-terms    (significant-terms msg)]
    (and (re-find fix-commit-pattern msg)
         (seq claim-terms)
         (boolean (some claim-terms msg-terms)))))

;; =============================================================================
;; Per-kind classifiers (pure functions of claim + state-sources)
;; =============================================================================

(defn- classify-by-kanban
  "Resolved when status is :done. Active for in-flight states.
   nil ⇒ task was purged from the board ⇒ :stale."
  [claim {:keys [kanban-status-fn]}]
  (let [tid    (ref-id claim)
        status (when-not (str-blank? tid) (safe-call kanban-status-fn tid))]
    (cond
      (str-blank? tid)                 :unknown
      (= ::error status)               :unknown
      (= :done status)                 :resolved
      (#{:todo :doing :review} status) :active
      (nil? status)                    :stale
      :else                            :unknown)))

(defn- classify-by-commit
  "Resolved if any commit since wrap matches the claim's referenced hash."
  [claim {:keys [git-log-since-fn]}]
  (let [hash    (ref-id claim)
        since   (claim-since-ms claim)
        commits (when-not (str-blank? hash)
                  (safe-call git-log-since-fn {:hash hash :since-ms since}))]
    (cond
      (str-blank? hash)   :unknown
      (= ::error commits) :unknown
      (seq commits)       :resolved
      :else               :active)))

(defn- classify-by-file
  "Bug-on-file: resolved if (a) defn at path:line still exists AND
   (b) some commit touching that path since wrap mentions 'fix'.
   Defn vanished entirely ⇒ :stale (file/defn deleted)."
  [claim {:keys [git-log-since-fn carto-defn-fn]}]
  (let [path    (ref-id claim)
        line    (ref-line claim)
        defn    (when-not (str-blank? path)
                  (safe-call carto-defn-fn {:path path :line line}))
        since   (claim-since-ms claim)
        commits (when-not (str-blank? path)
                  (safe-call git-log-since-fn {:path path :since-ms since}))]
    (cond
      (str-blank? path)                                       :unknown
      (or (= ::error defn) (= ::error commits))               :unknown
      (nil? defn)                                             :stale
      (some #(commit-message-resolves-claim? % claim)
            commits)                                          :resolved
      :else                                                   :active)))

(defn- classify-by-memory
  "Open-question: resolved when memory holds an entry tagged with the
   claim's tags ∪ #{\"resolved\"}."
  [claim {:keys [memory-query-fn]}]
  (let [tags    (claim-tags claim)
        since   (claim-since-ms claim)
        answers (safe-call memory-query-fn
                           {:tags    (vec (conj tags "resolved"))
                            :since-ms since})]
    (cond
      (= ::error answers) :unknown
      (empty? tags)       :unknown
      (seq answers)       :resolved
      :else               :active)))

(defn- classify-by-supersedes
  "Decision-claim: resolved if KG holds an outgoing :supersedes from the
   referenced decision/memory id."
  [claim {:keys [kg-traverse-fn]}]
  (let [start (ref-id claim)
        edges (when-not (str-blank? start)
                (safe-call kg-traverse-fn
                           {:start-node start
                            :relations  [:supersedes]
                            :direction  :outgoing}))]
    (cond
      (str-blank? start) :unknown
      (= ::error edges)  :unknown
      (seq edges)        :resolved
      :else              :active)))

;; =============================================================================
;; Dispatch on :claim/type
;; =============================================================================
;;
;; Two axes of openness:
;;   1. Adding a new claim-type → register a new defmethod on classify-claim.
;;   2. Adding a new (type, ref-kind) combo for an existing type → add one
;;      entry to `ref-kind-classifiers`. The `:any` slot wins when the type
;;      ignores ref-kind (e.g. :open-question routes everything to memory).

(def ref-kind-classifiers
  "Data-driven dispatch: (claim-type → ref-kind → classifier-fn).
   Public so downstream code may swap! a registry atom of this shape if
   it ever grows — for now a literal map is enough and keeps reads cheap."
  {:blocker       {:kanban classify-by-kanban
                   :commit classify-by-commit
                   :file   classify-by-file}
   :in-flight     {:kanban classify-by-kanban
                   :commit classify-by-commit}
   :decision      {:decision classify-by-supersedes
                   :memory   classify-by-supersedes}
   :bug           {:commit classify-by-commit
                   :file   classify-by-file}
   :open-question {:any classify-by-memory}})

(defn- dispatch-by-ref-kind
  "Look up the (claim-type, ref-kind) classifier in `ref-kind-classifiers`
   and invoke it. Falls back to the type's `:any` slot, then `:unknown`."
  [claim state-sources claim-type]
  (let [type-table (get ref-kind-classifiers claim-type)
        f          (or (get type-table (ref-kind claim))
                       (get type-table :any))]
    (if f (f claim state-sources) :unknown)))

(defmulti classify-claim
  "Classify a single claim. Methods consume (claim state-sources now-ms);
   `now-ms` is reserved for future time-window predicates and currently
   unused — methods may ignore it."
  (fn [claim _state-sources _now-ms] (:claim/type claim)))

(defmethod classify-claim :blocker       [c ss _now] (dispatch-by-ref-kind c ss :blocker))
(defmethod classify-claim :in-flight     [c ss _now] (dispatch-by-ref-kind c ss :in-flight))
(defmethod classify-claim :decision      [c ss _now] (dispatch-by-ref-kind c ss :decision))
(defmethod classify-claim :bug           [c ss _now] (dispatch-by-ref-kind c ss :bug))
(defmethod classify-claim :open-question [c ss _now] (dispatch-by-ref-kind c ss :open-question))
(defmethod classify-claim :default       [_ _ _]     :unknown)

;; =============================================================================
;; Public entry
;; =============================================================================

(defn reconcile-claims
  "Partition `claims` into reconciliation buckets via injected
   `state-sources`.

   Params (single map):
     :claims         vector of claim maps (see schema 20260429185822-40cdfeea)
     :state-sources  map of injected fns; see contract above.
                     Missing keys default to nil — a claim whose required
                     state-source is absent classifies :unknown.
     :now-ms         epoch-ms 'now' (forward-compat slot for time predicates)

   Returns:
     {:active   [claim ...]
      :resolved [claim ...]
      :stale    [claim ...]
      :unknown  [claim ...]}

   Pure: deterministic in (claims, state-sources, now-ms). Bucket order
   preserves input order."
  [{:keys [claims state-sources now-ms]
    :or   {claims [] state-sources {}}}]
  (let [tagged (mapv (fn [c] [c (classify-claim c state-sources now-ms)]) claims)
        bucket (fn [k] (mapv first (filter #(= k (second %)) tagged)))]
    {:active   (bucket :active)
     :resolved (bucket :resolved)
     :stale    (bucket :stale)
     :unknown  (bucket :unknown)}))

;; =============================================================================
;; Contract
;; =============================================================================

(def Claim
  "A `:claim/...` map (schema 20260429185822-40cdfeea). Open: the classifiers
   read further `:claim/*` keys per type."
  [:map [:claim/type {:optional true}
         [:keyword {:gen/elements [:blocker :in-flight :decision :bug :open-question :other]}]]])

(def StateSources
  "Injected state-source fns, all optional (see the contract above)."
  [:map
   [:kanban-status-fn {:optional true} ifn?]
   [:git-log-since-fn {:optional true} ifn?]
   [:kg-traverse-fn {:optional true} ifn?]
   [:carto-defn-fn {:optional true} ifn?]
   [:memory-query-fn {:optional true} ifn?]])

(def Buckets
  "The four reconciliation buckets, each in input order."
  [:map
   [:active [:vector Claim]]
   [:resolved [:vector Claim]]
   [:stale [:vector Claim]]
   [:unknown [:vector Claim]]])

(m/=> reconcile-claims
      [:=> [:cat [:map
                  [:claims {:optional true} [:sequential {:gen/max 4} Claim]]
                  [:state-sources {:optional true} StateSources]
                  [:now-ms {:optional true} [:maybe :int]]]]
       Buckets])
