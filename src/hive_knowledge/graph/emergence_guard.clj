;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.emergence-guard
  "Pre-creation gate for synthetic L3 nodes.

   Every cluster must clear two guards before any KG write
   (KG-write-guard axiom 20260429130205):

   1. Member resolution — every member id must resolve to a live entry.
      A dangling member (deleted/expired entry) aborts creation wholesale;
      no partial synthetic is written. Fails CLOSED: an unresolvable member
      is treated as dangling, never assumed present.
   2. Scope derivation — the synthetic scope is derived from the actual
      project scopes of its members, not declared by the caller. Mixed-scope
      clusters with no common ancestor are rejected rather than mislabeled.

   SOLID-S: validation + scope derivation only — no creation, no detection."
  (:require [hive-knowledge.graph.navigate.lookup :as lookup]
            [clojure.set :as set]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(def ^:private no-scope ::no-scope)

(defn resolve-members
  "Resolve members into {:resolved {id scope} :dangling #{id}}.

   scope is the entry :project-id, or ::no-scope when the entry resolves
   but carries no project. Dangling = entry does not resolve at all."
  [member-ids]
  (reduce
   (fn [acc mid]
     (if-let [entry (lookup/get-entry mid)]
       (assoc-in acc [:resolved mid] (or (:project-id entry) no-scope))
       (update acc :dangling conj mid)))
   {:resolved {} :dangling #{}}
   member-ids))

(m/=> resolve-members [:=> [:cat [:sequential :string]] [:map [:resolved [:map-of :string :any]] [:dangling [:set :string]]]])

(defn- segments
  [s]
  (when (and s (not= s no-scope))
    (->> (str/split (str s) #"[:/]")
         (remove str/blank?)
         vec)))

(defn- common-prefix
  [seqs]
  (when (seq seqs)
    (reduce
     (fn [acc s]
       (->> (map vector acc s)
            (take-while (fn [[a b]] (= a b)))
            (mapv first)))
     (first seqs)
     (rest seqs))))

(defn common-ancestor
  "Longest common scope ancestor across scope strings (split on : and /).
   Returns the joined ancestor string, or nil when there is no shared root."
  [scopes]
  (let [segs (keep segments scopes)
        pref (common-prefix segs)]
    (when (seq pref)
      (str/join "/" pref))))

(m/=> common-ancestor [:=> [:cat [:sequential :any]] [:maybe :string]])

(defn derive-scope
  "Derive a single synthetic scope from member scopes.

   `fallback` substitutes for members that resolved but carry no project.
   Returns Result<scope-string>:
     - ok  single shared scope, or a common ancestor of mixed scopes
     - err :no-resolvable-scope  when nothing usable remains
     - err :mixed-scope          when scopes diverge with no common ancestor"
  [member-scopes fallback]
  (let [scopes (->> member-scopes
                    (map #(if (= % no-scope) fallback %))
                    (remove nil?)
                    (remove #(= % no-scope))
                    distinct
                    vec)]
    (cond
      (empty? scopes)      (r/err :no-resolvable-scope {})
      (= 1 (count scopes)) (r/ok (first scopes))
      :else                (if-let [anc (common-ancestor scopes)]
                             (r/ok anc)
                             (r/err :mixed-scope {:scopes scopes})))))

(m/=> derive-scope [:=> [:cat [:sequential :any] :any] [:or [:map [:ok :string]] [:map [:error :keyword]]]])

(defn validate-cluster
  "Gate a cluster for synthetic creation.

   `declared-scope` (the detection scope) is the fallback scope for members
   that resolve but carry no project of their own.

   Returns Result:
     - ok  {:scope s :members #{...}}  validated set + derived scope
     - err :dangling-members   any member fails to resolve
     - err :too-few-resolved   fewer than 2 live members
     - err :mixed-scope        members span scopes with no common ancestor
     - err :no-resolvable-scope  no member yields a scope"
  [member-ids declared-scope]
  (let [{:keys [resolved dangling]} (resolve-members member-ids)]
    (cond
      (seq dangling)
      (r/err :dangling-members {:dangling (vec dangling)
                                :resolved-count (count resolved)})

      (< (count resolved) 2)
      (r/err :too-few-resolved {:count (count resolved)})

      :else
      (let [scope-res (derive-scope (vals resolved) declared-scope)]
        (if (r/err? scope-res)
          scope-res
          (r/ok {:scope (:ok scope-res)
                 :members (set (keys resolved))}))))))

(m/=> validate-cluster [:=> [:cat [:sequential :string] :any] [:or [:map [:ok :map]] [:map [:error :keyword]]]])

(defn covered-by-existing?
  "True when an existing member-set already covers `members` at >= overlap.
   Pure helper for dedup against prior synthetics (set-overlap, not content)."
  [members existing-member-sets overlap]
  (let [cand (set members)]
    (boolean
     (some (fn [ex]
             (let [ex (set ex)
                   m  (max (count cand) (count ex))]
               (and (pos? m)
                    (>= (/ (double (count (set/intersection cand ex))) m) overlap))))
           existing-member-sets))))

(m/=> covered-by-existing? [:=> [:cat [:sequential :any] [:sequential :any] [:double {:min 0.0 :max 1.0}]] :boolean])
