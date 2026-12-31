;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.recall.canary
  "The fault taxonomy the golden recall suite is built on.

   The root failure of 2026-07-12 was not that recall broke. It is that recall
   broke SILENTLY. Search kept returning confident results with plausible
   scores, and nothing in the system could distinguish

       'the store holds no match'                      (a query outcome)
   from
       'the retrieval lane is broken'                  (a SYSTEM FAULT).

   Both wore the same costume: a short, confident, wrong list — or `[]`.

   This namespace names the second one, so a test can assert on it. Every
   predicate here returns a FAULT MAP rather than a boolean, so a failing
   `(is (nil? ...))` prints the diagnosis instead of `false`.

   The sibling copy for the hive-mcp side of the pipeline is
   `hive-mcp.recall.golden`. They are deliberately duplicated rather than
   shared: hive-mcp does not depend on hive-knowledge and must not learn to.
   The taxonomy is ~40 lines of pure predicate; a cross-repo dependency to
   save it would cost more than it saves."
  (:require [clojure.set :as set]))

(defn recall-fault
  "Nil when recall is healthy; otherwise a fault map.

     :label        — the case name, echoed back
     :populated?   — did the backend hold entries at query time?
     :results      — what came back (seq of maps, or a seq of ids)
     :must-contain — the ids/values that MUST be present
     :id-fn        — how to read an id off a result (default :id)

   Faults:
     :recall/empty-from-populated-store — zero rows from a store we KNOW is
         populated. Never a legitimate answer when the anchor is in the corpus.
     :recall/anchor-missing — rows came back but not the one that had to. The
         'confident and wrong' shape: indistinguishable from success at the
         call site, which is exactly why the outage was silent.

   `:populated? false` yields nil — an empty store returning nothing is honest,
   and a canary that cries wolf on it gets muted within a week."
  [{:keys [label populated? results must-contain id-fn]
    :or   {id-fn :id}}]
  (let [results (vec results)
        got     (set (keep (fn [r] (if (map? r) (id-fn r) r)) results))
        want    (set must-contain)
        missing (set/difference want got)]
    (cond
      (not populated?) nil

      (empty? results)
      {:fault        :recall/empty-from-populated-store
       :label        label
       :diagnosis    (str "a POPULATED backend returned zero rows. This is a "
                          "SYSTEM FAULT, not a query outcome.")
       :expected-ids (vec want)}

      (seq missing)
      {:fault        :recall/anchor-missing
       :label        label
       :diagnosis    (str "the backend returned " (count results) " confident rows "
                          "but not the anchor — the caller cannot tell this from "
                          "success.")
       :missing-ids  (vec missing)
       :returned-ids (vec got)}

      :else nil)))

(defn leak-fault
  "Nil when NOTHING that must be suppressed came back; otherwise a fault map.

   The dual of `recall-fault`. Recall failing loud is one half of correctness;
   a retracted memory riding back into an agent's context as current doctrine
   is the other, and it is the more dangerous half — the agent acts on it."
  [{:keys [label results must-not-contain id-fn] :or {id-fn :id}}]
  (let [got    (set (keep (fn [r] (if (map? r) (id-fn r) r)) results))
        leaked (set/intersection got (set must-not-contain))]
    (when (seq leaked)
      {:fault        :recall/suppressed-entry-returned
       :label        label
       :diagnosis    (str "a suppressed (superseded) entry was returned. It reads "
                          "as current doctrine to every downstream agent.")
       :leaked-ids   (vec leaked)
       :returned-ids (vec got)})))

(defn err?
  "hive-dsl r/err shape, without requiring hive-dsl here."
  [x]
  (and (map? x) (contains? x :error)))
