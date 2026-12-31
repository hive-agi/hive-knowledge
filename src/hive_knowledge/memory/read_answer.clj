;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.memory.read-answer
  "One reading of a hive-spi IMemoryStore query-entries / search-similar
   answer for callers that hold the port directly.

   A store whose backend failed answers a MAP, not entries (hive-milvus:
   {:error :milvus/read-incomplete :failed [...] :partial [...]}). Iterated
   as-is, that map seqs as key/value pairs: `(keep :id)` drops them all and
   `mapcat` feeds vectors where entries were expected. `entries` turns any
   non-entry answer into an explicit, logged empty read, so a failed read is
   never mistaken for (or crashes as) a list of entries."
  (:require [taoensso.timbre :as log]
            [malli.core :as m]))

(defn failed-read?
  "True when RESULT is not a sequence of entries: a store error map, or any
   other non-sequential answer. nil (no rows) is not a failure."
  [result]
  (and (some? result)
       (not (and (sequential? result) (every? map? result)))))

(defn entries
  "The entries in a store read RESULT as a vector. A failed read (see
   `failed-read?`) answers [] and logs a warning naming WHAT was read and the
   answer's :error, so the degradation is visible, never silent."
  [what result]
  (if (failed-read? result)
    (do (log/warn "memory read failed; treating as no entries"
                  {:read what
                   :error (when (map? result) (:error result))
                   :failed (when (map? result) (:failed result))})
        [])
    (vec result)))

(m/=> failed-read? [:=> [:cat :any] :boolean])
(m/=> entries [:=> [:cat :any :any] [:vector map?]])
