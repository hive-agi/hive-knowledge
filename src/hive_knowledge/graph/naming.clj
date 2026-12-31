;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.naming
  "Cohesion- and size-gated naming stage for emergent clusters.

   The last stage before a cluster is surfaced to a human for ratification.
   It does NOT create synthetic nodes and does NOT force a name: under the
   Hermeneutics ritual (20260415154915) naming an attractor is a human
   judgment, and 'if the attractor doesn't name cleanly, it's not yet an
   attractor — don't force crystal formation'.

   A candidate must clear, in order:
   1. size gate     — member count within [min,max]; attractors are small
   2. cohesion gate — structural cohesion over threshold
   3. content gate  — members share an extractable topical signal; with no
                      shared signal the cluster is incoherent and REJECTED
                      (forced naming forbidden)
   4. dedup gate    — no existing L3 already covers the same attractor

   On success it emits a naming PROPOSAL: a provisional handle + one-liner
   derived from the shared content signal, the ranked signal, and member
   evidence — all flagged :ratify-required, never persisted. The human (or
   a coordinating reviewer) authors the final name, invariants, and
   anti-patterns from the evidence."
  (:require [hive-knowledge.graph.navigate.lookup :as lookup]
            [clojure.set :as set]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-knowledge.graph.schemas :as gs]))

(def ^:const min-members 3)
(def ^:const max-members 15)
(def ^:const min-cohesion 0.45)
(def ^:const min-shared-signal 2)
(def ^:const dup-overlap 0.6)

(def ^:private stop-tokens
  #{"the" "and" "for" "with" "that" "this" "from" "into" "not" "are" "was"
    "has" "have" "via" "per" "use" "used" "uses" "when" "then" "than" "but"
    "all" "any" "one" "two" "you" "your" "its" "out" "new" "old" "see"
    "scope" "hive" "note" "decision" "convention" "axiom" "principle"})

(def ^:private meta-tag-prefixes
  ["agent:" "scope:" "kg:"])

(def ^:private meta-tags
  #{"catchup-priority" "permanent" "inviolable" "migrated-from-automemory"
    "axiom" "principle" "decision" "convention" "note" "snippet" "plan"
    "knowledge" "ingestion" "ephemeral" "short" "medium" "long"})

(defn- meta-tag?
  "True for operational/bookkeeping tags that carry no topical signal."
  [t]
  (or (contains? meta-tags t)
      (boolean (some #(str/starts-with? t %) meta-tag-prefixes))))

(defn- tokenize
  [s]
  (when s
    (->> (str/split (str/lower-case (str s)) #"[^a-z0-9-]+")
         (remove str/blank?)
         (remove stop-tokens)
         (filter #(>= (count %) 4)))))

(defn- entry-signal
  "Topical token set for an entry: tags + tokens of its first content line."
  [entry]
  (let [tags (->> (or (:tags entry) [])
                  (map str/lower-case)
                  (remove meta-tag?))
        head (->> (str/split-lines (str (:content entry)))
                  (remove str/blank?)
                  first)]
    {:tags   (set tags)
     :tokens (set (concat tags (tokenize head)))}))

(defn shared-signal
  "Tokens/tags shared by >= min-shared-signal entries, ranked by frequency.
   Empty when members do not cohere topically."
  [entries]
  (let [freq (->> entries (mapcat (comp :tokens entry-signal)) frequencies)]
    (->> freq
         (filter (fn [[_ n]] (>= n min-shared-signal)))
         (sort-by (comp - val))
         (mapv key))))

(m/=> shared-signal [:=> [:cat [:sequential :map]] [:vector :string]])

(defn- duplicate-of
  "The first existing L3 whose token set covers the candidate signal at
   >= dup-overlap, or nil. Guards against re-proposing CPPB/Stratification."
  [signal existing-l3s]
  (let [sig-set (set (take 6 signal))]
    (when (seq sig-set)
      (some (fn [l3]
              (let [l3-tokens (:tokens (entry-signal l3))
                    overlap   (count (set/intersection sig-set l3-tokens))]
                (when (>= overlap (max 2 (int (Math/ceil (* dup-overlap (count sig-set))))))
                  (or (:id l3) (:handle l3) true))))
            existing-l3s))))

(defn- ->handle
  "Provisional kebab handle from the top signal tokens (human ratifies)."
  [signal]
  (->> signal (take 3) (str/join "-")))

(defn name-candidate
  "Gate + prepare a naming proposal for a cluster.

   Args:
     cluster      {:members #{ids} :cohesion <0-1> :scope s ...}
     existing-l3s seq of existing L3 entry maps to dedup against (e.g. CPPB,
                  Stratification). May be empty to skip dedup.

   Returns Result:
     ok  {:status :nameable
          :handle <provisional-kebab>
          :one-liner <provisional, ratify-required>
          :signal [tokens...]
          :evidence [{:id :type :tags :preview} ...]
          :invariants []        ;; authored by human from evidence
          :anti-patterns []     ;; authored by human from evidence
          :members [...] :scope s :cohesion c
          :ratify-required true}
     err :too-small / :too-large / :low-cohesion / :incoherent / :duplicate"
  [cluster existing-l3s]
  (let [members  (vec (:members cluster))
        n        (count members)
        cohesion (or (:cohesion cluster) 0.0)]
    (cond
      (< n min-members)
      (r/err :too-small {:count n :min min-members})

      (> n max-members)
      (r/err :too-large {:count n :max max-members})

      (< cohesion min-cohesion)
      (r/err :low-cohesion {:cohesion cohesion :min min-cohesion})

      :else
      (let [entries (keep lookup/get-entry members)
            signal  (shared-signal entries)]
        (cond
          (< (count signal) 1)
          (r/err :incoherent {:reason "no shared topical signal across members"
                              :members n})

          (duplicate-of signal existing-l3s)
          (r/err :duplicate {:covered-by (duplicate-of signal existing-l3s)
                             :signal (vec (take 6 signal))})

          :else
          (r/ok {:status         :nameable
                 :handle         (->handle signal)
                 :one-liner      (str "PROVISIONAL: candidate attractor around "
                                      (str/join ", " (take 4 signal))
                                      " (" n " members, scope " (:scope cluster)
                                      ") — ratify or reject")
                 :signal         signal
                 :evidence       (vec (keep #(lookup/node-preview %) members))
                 :invariants     []
                 :anti-patterns  []
                 :members        members
                 :scope          (:scope cluster)
                 :cohesion       cohesion
                 :ratify-required true}))))))

(m/=> name-candidate [:=> [:cat :map [:sequential :map]] [:or [:map [:ok :map]] [:map [:error :keyword]]]])
