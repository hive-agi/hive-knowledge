;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.vector.store
  "IVectorStore protocol -- ISP-compliant narrow interface for vector stores.

   L0 hot-tier consumers depend on this, NOT concrete backends.
   ALL methods return hive-dsl.result Result values -- no exceptions cross
   the protocol boundary.

   Contrast with IVectorIndex (vector/protocol.clj) which is HNSW-specific
   and exposes lifecycle methods. IVectorStore is backend-agnostic (Qdrant,
   hnswlib, in-memory) and delegates lifecycle to IAddon.

   Error categories (backend-agnostic :store/ prefix):
     :store/write-failed   - add!/update!/delete! persistence failure
     :store/read-failed    - get-by-id retrieval failure
     :store/search-failed  - search/query-by-tags failure
     :store/not-connected  - backend not initialized
     :store/circuit-open   - circuit breaker tripped
     :store/timeout        - operation exceeded deadline
     :store/not-found      - entry does not exist

   See decision an earlier design decision.
   an earlier design decision (SOLID backend abstraction)."
  (:refer-clojure :exclude [get]))

;; Sentinel for version-gating: consumers can assert
;; (= ::v1 IVectorStore-sentinel) to detect protocol drift.
(defonce ^{:doc "Protocol version sentinel. Current: ::v1."}
  IVectorStore-sentinel ::v1)

(defprotocol IVectorStore
  "ISP-compliant vector store protocol.
   Every method returns a hive-dsl.result Result (ok or err).

   Implementations: QdrantVectorStore, HnswlibVectorStore, InMemoryVectorStore."

  (add!
    [this entry]
    "Persist an entry with its embedding vector.
     entry map keys:
       :id        - string, unique identifier
       :vector    - float-array or seq of doubles
       :payload   - map of metadata (tags, source, timestamps, etc.)
     Returns (ok entry) on success, (err {:error :store/write-failed ...}) on failure.")

  (get-by-id
    [this id]
    "Retrieve a single entry by its string ID.
     Returns (ok entry-map) or (err {:error :store/not-found ...}).")

  (update!
    [this id entry]
    "Update an existing entry. Replaces vector and/or payload.
     id    - string identifier of the entry to update
     entry - map with :vector and/or :payload (partial update OK)
     Returns (ok updated-entry) or (err {:error :store/write-failed ...}).")

  (delete!
    [this id]
    "Delete an entry by ID.
     Returns (ok {:deleted true}) or (err {:error :store/write-failed ...}).")

  (search
    [this query-vec opts]
    "Vector similarity search.
     query-vec - float-array or seq of doubles
     opts map:
       :k       - number of results (default 10)
       :filter  - optional metadata filter map
       :score?  - include similarity score (default true)
     Returns (ok [{:id str :score float :payload map} ...]) sorted by relevance.")

  (query-by-tags
    [this tags opts]
    "Metadata-only filter query (no vector similarity).
     tags - set or seq of tag strings to match
     opts map:
       :match-mode - :all (AND, default) or :any (OR)
       :limit      - max results (default 100)
       :offset     - pagination offset (default 0)
     Returns (ok [entry ...]) or (err {:error :store/search-failed ...})."))
