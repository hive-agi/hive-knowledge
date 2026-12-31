;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.vector.protocol
  "Thin vector store abstraction over HNSW implementations.

   Separates the vector index concern from metadata storage and
   embedding generation. Allows swapping Proximum for JVector or
   another HNSW impl without touching the memory store layer.

   Two logical stores compose a memory backend:
     IVectorIndex — vectors (insert/search/delete)
     metadata DB  — structured fields (Datahike Datalog)")

;; =============================================================================
;; IVectorIndex Protocol
;; =============================================================================

(defprotocol IVectorIndex
  "Protocol for HNSW-based vector index operations.
   Implementations must handle their own lifecycle and persistence."

  (init-index! [this opts]
    "Initialize or connect to the vector index.
     opts map:
       :dim      - embedding dimension (default: 384)
       :capacity - max vectors (default: 100000)
       :backend  - :file or :memory
       :path     - store path (file backend only)
     Returns this on success, throws on unrecoverable failure.")

  (insert! [this id embedding]
    "Insert or update a vector by string ID.
     embedding is a float-array or seq of doubles.
     Returns {:inserted true} or {:inserted false :reason msg}.")

  (delete-vec! [this id]
    "Remove a vector by ID.
     Returns {:deleted true} or {:deleted false :reason msg}.")

  (search-nearest [this query-vec k]
    "Find k nearest neighbors to query-vec.
     Returns [{:id str :distance float} ...] sorted by distance (ascending).")

  (flush-index! [this]
    "Persist in-memory changes to disk (file backend).
     No-op for memory backend. Returns {:flushed true}.")

  (index-stats [this]
    "Return index statistics map:
       :initialized? bool
       :count        int — number of indexed vectors
       :dim          int — embedding dimension
       :capacity     int — max capacity
       :backend      keyword — :file or :memory"))
