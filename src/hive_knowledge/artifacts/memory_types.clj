;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.artifacts.memory-types
  "The memory types of the agentic run ledger and the artifact registry.

   `evidence`, `sighting` and `fixture-record` are written by every run ledger
 but nothing defines them: the host
   auto-registers each on first write with `default-type-def` (no real
   description, duration :medium, no catchup). `artifact` is the new registry
   row for a file under .hive/artifacts/<lane>/ (an earlier design decision,
   point 5).

   The :duration of each definition is the INTENDED default, not an enforced
   one. The host applies only a permanent registry default on an add
   (`effective-duration` in hive-mcp, card [HIVE-ARTIFACTS-H1]); any other
   registered duration is ignored and an add lands `long`. A writer must
   therefore pass `duration` explicitly, for example
   `(:duration (get (definitions) :artifact))`.

   Strata:
     Collect   `type-defs`            the definitions, one data value
     Promote   `definitions`          pure answer of that value
     Boundary  `install!`             validates and registers them through the host seam

   `install!` goes through `hive-knowledge.host.memory-types/register!`, the
   soft seam: with no hive-mcp on the classpath it is a no-op and the types
   keep working, auto-registered on first write. The host registry is an
   assoc into a map, so registering twice is an update, never an error."
  (:require [hive-dsl.result :as r]
            [hive-knowledge.host.memory-types :as host-types]
            [malli.core :as m]
            [malli.error :as me]
            [taoensso.timbre :as log]))

;; =============================================================================
;; Collect
;; =============================================================================

(def type-defs
  "Memory type keyword -> definition, in the shape of
   `hive-mcp.memory.type-registry`'s base registry: :description, :abstraction,
   :duration, :mcp?, :catchup. :duration is the intended default (see the
   namespace docstring: the host does not apply it, the writer passes it).
   :catchup nil: none of these is a catchup lane, a ledger must not flood
   session catchup."
  {:evidence
   {:description (str "Pointer to the proof of a run or lane: a file, log or snapshot, "
                      "cited by path and sha256. Tag run:<RUN-ID> evidence:<sha256-12>.")
    :abstraction 2 :duration :long :mcp? true :catchup nil}

   :sighting
   {:description (str "A re-observation of a known finding, refining the finding's entry "
                      "(kg refines). Tag run:<RUN-ID> verdict:<v> evidence:<sha256-12>.")
    :abstraction 2 :duration :long :mcp? true :catchup nil}

   :fixture-record
   {:description (str "A record a run created and must clean up. One entry per record, tag "
                      "run:<RUN-ID> cleanup:pending|done system:<fb|pg|ui>. Intended duration "
                      "medium, not short: a short TTL can expire the ledger before cleanup "
                      "runs. The writer passes duration explicitly; the host does not apply it.")
    :abstraction 2 :duration :medium :mcp? true :catchup nil}

   :artifact
   {:description (str "Registry row for a file under .hive/artifacts/<lane>/: path, kind, sha256, "
                      "bytes, lane, run, card. The entry's duration is meant as the file's "
                      "retention: the writer passes duration explicitly, the host does not "
                      "apply the definition's default.")
    :abstraction 2 :duration :medium :mcp? true :catchup nil}})

;; =============================================================================
;; Contracts
;; =============================================================================

(def TypeDef
  "The definition shape the host registry expects of a memory type."
  [:map {:closed true}
   [:description [:string {:min 1}]]
   [:abstraction [:int {:min 1 :max 4}]]
   [:duration [:enum :ephemeral :short :medium :long :permanent]]
   [:mcp? :boolean]
   [:catchup [:maybe :map]]])

(def TypeDefs
  "A map from type keyword to its definition."
  [:map-of :keyword TypeDef])

(def ^:private Installed
  "What `install!` answers: the registered types, or a Result error."
  [:or
   [:map [:types [:vector :keyword]]]
   [:map [:error :keyword] [:explain :any]]])

;; =============================================================================
;; Promote
;; =============================================================================

(defn definitions
  "The definitions of the memory types this namespace owns, as a map from type
   keyword to TypeDef. Pure: the constant `type-defs`. Its shape is pinned by
   this namespace's test, and `install!` checks it again before the host sees it."
  []
  type-defs)

;; =============================================================================
;; Boundary
;; =============================================================================

(defn install!
  "Register every type of DEFS (default `definitions`) through REGISTER, a (fn
   [type-kw type-def]) port, `host-types/register!` by default (the soft host
   seam, a no-op without hive-mcp; bind `host-types/*writer*` to aim it
   elsewhere). Idempotent: the host registry assocs, so a second call updates
   in place.

   Returns {:types [type-kw ...]}. When DEFS do not match `TypeDefs`, registers
   nothing, logs at warn and returns the Result error
   {:error :artifacts/invalid-type-defs :explain <humanized>}."
  ([] (install! host-types/register!))
  ([register] (install! register (definitions)))
  ([register defs]
   (if (m/validate TypeDefs defs)
     (do (doseq [[k v] defs] (register k v))
         {:types (vec (keys defs))})
     (let [explain (me/humanize (m/explain TypeDefs defs))]
       (log/warn "artifact memory type definitions do not match TypeDef; nothing registered"
                 explain)
       (r/err :artifacts/invalid-type-defs {:explain explain})))))

(m/=> definitions [:=> [:cat] TypeDefs])
(m/=> install! [:function
                [:=> [:cat] Installed]
                [:=> [:cat ifn?] Installed]
                [:=> [:cat ifn? :any] Installed]])
