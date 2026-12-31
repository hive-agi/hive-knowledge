;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.memory.kgmem-batch
  "Optional batch capability for IKGMem: hydrate a whole logic-search window
   in ONE store round-trip instead of one per id.

   ## Why

   core.logic evaluates `tag-of` / `type-of` / `scope-of` goals once per
   candidate id. Against the production adapter each of those is a vector-store
   `get-entry-by-id`, and on Milvus every one is a gRPC call that milvus-clj
   runs on a `clojure.core/future` (the unbounded agent send-off pool). A
   window of W ids meant up to 2W pool threads per search; with Milvus slow or
   down each stayed parked after its bounded deref gave up (MILVUS-DEREF-BOUND
   bounds the WAIT, not the THREAD), so they piled up.

   `mem-prefetch` turns that into one batched read (IMemoryStoreBatch
   get-entries on the host) and answers the per-id goals from the snapshot.

   ## Fail-fast

   When the store reports its circuit open, `mem-prefetch` answers
   `(err :kgmem/store-unavailable ...)` WITHOUT touching the store, and
   logic-search lowers that to its own err; smart-search then passes the
   vanilla result set through. No thread is spawned on that path.

   ## Reload-safety

   Same defonce-flag guard as `kgmem/IKGMem`: re-evaluating `defprotocol`
   would drop the adapter's extension."
  (:require [hive-dsl.result :as r]
            [hive-knowledge.memory.kgmem :as kgmem]
            [malli.core :as m]))

(defonce ^:private -ikgmem-batch-defined? (atom false))

(when (compare-and-set! -ikgmem-batch-defined? false true)
  (defprotocol IKGMemBatch
    "Optional IKGMem capability: batch-hydrate entry metadata for a window."
    (mem-prefetch [this ids]
      "Fetch tags+meta for every id in `ids` in one bounded store call.
       Returns a hive-dsl Result: `(ok kgmem-view)` where `kgmem-view` is an
       IKGMem answering mem-tags-of / mem-meta for those ids from memory, or
       `(err :kgmem/store-unavailable {...})` when the store's circuit is open
       or the batch read failed. MUST NOT spawn a thread per id.")))

(defn batch-capable?
  "True when `store` extends IKGMemBatch."
  [store]
  (satisfies? IKGMemBatch store))

;; =============================================================================
;; Snapshot view
;; =============================================================================

(defrecord PrefetchedKGMem [delegate asked entries]
  kgmem/IKGMem
  (mem-tags-of [_ id]
    (if (contains? asked id)
      (set (or (:tags (get entries id)) []))
      (kgmem/mem-tags-of delegate id)))

  (mem-edges-from [_ id relation]
    (kgmem/mem-edges-from delegate id relation))

  (mem-edges-to [_ id relation]
    (kgmem/mem-edges-to delegate id relation))

  (mem-meta [_ id]
    (if (contains? asked id)
      (when-let [e (get entries id)]
        {:type    (:type e)
         :scope   (:project-id e)
         :created (:created e)})
      (kgmem/mem-meta delegate id)))

  (mem-window [_ seed-ids depth]
    (kgmem/mem-window delegate seed-ids depth))

  (mem-window [_ seed-ids depth opts]
    (kgmem/mem-window delegate seed-ids depth opts)))

(defn ->view
  "Wrap `delegate` with a snapshot of `entries` (entry maps carrying :id)
   covering `ids`. An id in `ids` the store did not return is unknown
   (#{} tags, nil meta), exactly what the per-id lookup answered. Ids outside
   `ids` fall through to `delegate`."
  [delegate ids entries]
  (->PrefetchedKGMem delegate
                     (set ids)
                     (into {} (keep (fn [e] (when-let [id (:id e)] [id e]))) entries)))

(defn hydrate
  "The adapter-side body of `mem-prefetch`, with its effects injected so it
   is testable against a stub store:

     :circuit-open? (fn []) -> truthy when the store is known down. Checked
                    FIRST; when open the store is never called.
     :get-entries   (fn [ids]) -> seq of entry maps. Called EXACTLY ONCE for
                    the whole id set (one batched round-trip), never per id.

   Returns (ok view) or (err :kgmem/store-unavailable {:reason ...})."
  [delegate ids {:keys [circuit-open? get-entries]}]
  (let [ids (vec (distinct (remove nil? ids)))]
    (cond
      (empty? ids)
      (r/ok (->view delegate [] []))

      (and circuit-open? (circuit-open?))
      (r/err :kgmem/store-unavailable {:reason :circuit-open :ids (count ids)})

      (nil? get-entries)
      (r/err :kgmem/store-unavailable {:reason :no-batch-read})

      :else
      (try
        (r/ok (->view delegate ids (vec (get-entries ids))))
        (catch Throwable t
          (r/err :kgmem/store-unavailable {:reason :batch-read-failed
                                           :cause  (ex-message t)}))))))

(defn prefetch
  "Hydrate `ids` through `store` when it is batch-capable.
   Returns (ok view), (ok store) when not batch-capable, or the store's err."
  [store ids]
  (if (batch-capable? store)
    (let [res (mem-prefetch store ids)]
      (if (and (map? res) (or (r/ok? res) (contains? res :error)))
        res
        (r/err :kgmem/store-unavailable {:reason :bad-prefetch-answer})))
    (r/ok store)))

(def Entries
  "Entry maps a batch read answers."
  [:maybe [:sequential [:map-of :keyword :any]]])

(m/=> hydrate [:=> [:cat kgmem/KGMem [:maybe [:sequential :any]]
                        [:map [:circuit-open? {:optional true} [:maybe ifn?]]
                              [:get-entries {:optional true} [:maybe ifn?]]]]
               [:or [:map [:ok kgmem/KGMem]] [:map [:error :keyword]]]])

(m/=> batch-capable? [:=> [:cat :any] :boolean])

(m/=> ->view [:=> [:cat kgmem/KGMem [:maybe [:sequential :any]] Entries] kgmem/KGMem])

(m/=> prefetch [:=> [:cat kgmem/KGMem [:maybe [:sequential :any]]]
                [:or [:map [:ok kgmem/KGMem]] [:map [:error :keyword]]]])
