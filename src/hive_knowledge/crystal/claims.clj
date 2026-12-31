;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.crystal.claims
  "Wrap-time claim extraction + supersedes scaffolding (SAA-reconcile step 4).

   Pipeline (called from crystal/synthesis after wrap content is generated):
     1. extract-claims     — LLM call returning vector of claim maps
     2. persist-claim-set! — sidecar memory entry tagged
                             [\"claim-set\" \"parent:<wrap-id>\"] +
                             :derived-from KG edge claim-set → wrap
     3. emit-supersedes!   — for each new claim, scan prior claim-sets in the
                             same project; where an older claim has the same
                             title AND is now :resolved per the step-2
                             reconciler, emit :supersedes edge
                             old-wrap → new-wrap

   Step-1 bench is still finalizing — uses v0 prompt + schema from snippets
   20260429185856-1c92b5eb (prompt) and 20260429185822-40cdfeea (schema).
   Step-2 reconciler is still in-flight — emit-supersedes! guards every call
   to hive-knowledge.catchup.reconciliation/reconcile-claims with try-resolve
   so its absence is benign (yields zero supersedes edges, never throws).

   All side effects rescue to nil so a failed claim-extract never poisons
   the wrap path.

   SOLID-S: Single Responsibility — wrap-time claim writes only.
   SOLID-O: Open for extension — model/prompt/limits are configurable."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [hive-knowledge.catchup.resolve :as resolve]
            [taoensso.timbre :as log]
            [hive-knowledge.crystal.synthesis :as synth]
            [malli.core :as m]
            [hive-knowledge.crystal.lifecycle-schema :as ls]))

;; =============================================================================
;; Configuration
;; =============================================================================

(def ^:const ^:private max-claims-per-wrap
  "Hard cap on claims persisted per wrap. Bounds claim-set size + KG fan-out."
  50)

(def ^:const ^:private max-prior-claim-sets-scanned
  "Max prior claim-sets pulled per supersedes pass. Bounds catchup latency."
  25)

;; Tag markers — make wrap-id provenance loud rather than silent.
;; A claim-set tagged :placeholder still anchors to a session-id; an
;; upstream wrap-persisted hook is expected to call rewrite-claim-set-parent!
;; once the canonical wrap memory id is known. Without that rewrite the
;; provenance edge from claim-set → wrap is permanently wrong; the
;; placeholder tag lets find-placeholder-claim-sets surface the gap.
(def ^:const placeholder-tag "parent-kind:placeholder")
(def ^:const canonical-tag   "parent-kind:canonical")

;; =============================================================================
;; v0 system prompt — see snippet 20260429185856-1c92b5eb
;; =============================================================================

(def ^:private extract-system-prompt
  "You extract structured CLAIMS from a session-summary note (a \"wrap\"). A claim is
a self-contained statement that can later be reconciled against project state
(kanban, git, KG, code) to determine if it is still active or has been resolved.

Output ONLY valid Clojure EDN — a vector of claim maps. No prose, no markdown,
no code fences. If no claims found, output [].

Schema (every key required unless marked optional):

  [{:claim/type     ; :blocker | :in-flight | :decision | :bug | :open-question
    :claim/title    ; ≤120 char one-line summary
    :claim/section  ; :key-decisions | :insights | :open-questions | :inline
    :claim/ref      ; {:kind :kanban :id \"ID\"}
                    ; OR {:kind :commit :hash \"...\"}
                    ; OR {:kind :file :path \"src/...\" :line 157}  ; :line optional
                    ; OR {:kind :memory :id \"...\"}
                    ; OR {:kind :decision :id \"...\"}
                    ; OR {:kind :nil}                              ; no checkable ref
    :claim/evidence ; raw text excerpt ≤200 chars that grounds the claim
    :claim/status-when-wrapped  ; :todo | :doing | :review | :done | :unknown
    } ...]

Type rules:
- :blocker        — items called out as still-blocking, hanging, broken, in todo
- :in-flight      — work explicitly moved to doing/inreview this session
- :decision       — listed under \"Key Decisions\"
- :bug            — defects/footguns/crashes/hangs/data-loss in Insights
- :open-question  — listed under \"Open Questions\"

Section rules — derive from nearest \"## \" header above the claim:
  \"Key Decisions\"      → :key-decisions
  \"Open Questions\"     → :open-questions
  \"Insights\"           → :insights
  any inline           → :inline

DO NOT extract from:
- \"Patterns Observed\"  (descriptive, not state)
- \"Connections\"        (handled by KG edges)
- \"Temporal Metadata\"  (timestamps only)

Idempotency: produce stable :claim/title — drop volatile clauses (timestamps,
counts), keep the load-bearing noun phrase. Same claim from re-extraction must
produce same title verbatim.")

(defn- build-user-prompt
  [wrap-content wrap-id]
  (str "Wrap id: " (or wrap-id "<unknown>") "\n"
       "Wrap created: " (.toString (java.time.Instant/now)) "\n\n"
       "Wrap content:\n"
       "<<<\n" (or wrap-content "") "\n>>>\n\n"
       "Output the EDN claims vector now."))

;; =============================================================================
;; LLM Call (mirrors crystal/synthesis backend wiring)
;; =============================================================================

;; =============================================================================
;; EDN parsing (with retry-on-parse-failure)
;; =============================================================================

(defn- strip-fences
  "If the model wraps output in ```edn / ```clojure fences, strip them."
  [s]
  (-> (or s "")
      (str/replace #"(?s)^\s*```(?:edn|clojure)?\n?" "")
      (str/replace #"(?s)\n?```\s*$" "")
      str/trim))

(defn- parse-claims-edn
  "Parse the LLM output into a claims vector. Returns nil on parse failure."
  [s]
  (try
    (let [parsed (edn/read-string {:default (fn [_ v] v)} (strip-fences s))]
      (when (vector? parsed) parsed))
    (catch Exception e
      (log/debug "claim-extract EDN parse failed:" (ex-message e))
      nil)))

;; =============================================================================
;; Public: extract-claims
;; =============================================================================

(defn extract-claims
  "Extract claims from a wrap-content string via LLM call.

   Returns a vector of claim maps (possibly empty). Never throws.
   On parse failure: retries once with a stricter EDN-only prefix.
   On second failure: returns [].
   The call walks the same ordered provider:model chain as wrap synthesis
   (crystal.synthesis/run-synthesis), so a dead first provider falls through
   to the next one; claims keep no backend or model of their own. The
   enclave LLM gate is consulted by run-synthesis per provider: when it
   refuses every provider no provider is called and [] is returned.

   `deps` as crystal.synthesis/host-synthesis-deps (default), for hosts and
   tests that supply their own models, backend factory, gate or chat port."
  ([wrap-content] (extract-claims wrap-content nil))
  ([wrap-content wrap-id] (extract-claims wrap-content wrap-id nil))
  ([wrap-content wrap-id deps]
   (rescue []
     (let [deps (or deps (synth/host-synthesis-deps))
           user (build-user-prompt wrap-content wrap-id)
           attempt (fn [sys-prompt]
                     (let [result (synth/run-synthesis
                                   deps
                                   [{:role "system" :content sys-prompt}
                                    {:role "user"   :content user}]
                                   [])]
                       (cond
                         (:skipped result)
                         (do (log/info "claim-extract: skipped by enclave llm policy")
                             ::skipped)

                         (:content result)
                         (:content result)

                         :else
                         (do (log/warn "claim-extract: no LLM backend produced a response, returning [].")
                             nil))))
           first-try (attempt extract-system-prompt)]
       (if (or (nil? first-try) (= ::skipped first-try))
         []
         (let [claims (or (parse-claims-edn first-try)
                          ;; Retry: prepend strict instruction.
                          (let [retry (attempt (str "Output ONLY valid EDN. "
                                                    extract-system-prompt))]
                            (when (string? retry) (parse-claims-edn retry))))]
           (->> (or claims [])
                (filter map?)
                (take max-claims-per-wrap)
                vec)))))))

;; =============================================================================
;; Persist claim-set as sidecar memory entry + :derived-from edge
;; =============================================================================

(defn- index-memory-entry!
  "Index a memory entry via the vectordb facade. Returns entry-id (string)
   or nil. Any non-string facade result (e.g. a degraded {:success? false
   :reconnecting? true} resilience envelope) is coerced to nil.
   Mirrors lsp_inference.persist/add-memory-entry! (same backend-agnostic path)."
  [entry project-id]
  (when-let [index-fn (resolve/try-resolve-sym
                       'hive-mcp.vectordb.facade/index-memory-entry!)]
    (try
      (let [inject-fn (resolve/try-resolve-sym
                      'hive-mcp.tools.memory.scope/inject-project-scope)
            tags      (cond-> (vec (:tags entry))
                        (and inject-fn project-id) (inject-fn project-id))
            result    (index-fn (cond-> {:type     (or (:type entry) :note)
                                         :content  (:content entry)
                                         :tags     tags
                                         :duration (or (:duration entry) :long)}
                                  project-id (assoc :project-id project-id)))]
        (when (string? result) result))
      (catch Exception e
        (log/warn "claim-set persist: index-memory-entry! failed:" (ex-message e))
        nil))))

(defn- find-existing-kg-edge
  "Return the existing edge map matching (from, to, relation), or nil.
   Used as the idempotency gate before add-edge!."
  [from to relation]
  (when-let [find-fn (resolve/try-resolve-sym
                      'hive-mcp.knowledge-graph.edges/find-edge)]
    (rescue nil (find-fn from to relation))))

(defn- add-kg-edge!
  "Add a KG edge with sensible defaults. Idempotent: when an edge with
   the same (from, to, relation) already exists, returns its id without
   inserting a duplicate. Returns edge-id (existing or newly minted) or
   nil on failure."
  [{:keys [from to relation scope confidence]
    :or   {confidence 1.0}}]
  (when-let [edge-fn (resolve/try-resolve-sym
                      'hive-mcp.knowledge-graph.edges/add-edge!)]
    (try
      (if-let [existing (find-existing-kg-edge from to relation)]
        (or (:kg-edge/id existing) (:db/id existing))
        (edge-fn {:from        from
                  :to          to
                  :relation    relation
                  :scope       scope
                  :confidence  confidence
                  :source-type :automated
                  :created-by  "hive-knowledge.crystal.claims"}))
      (catch Exception e
        (log/warn "claim-set KG edge failed:" (ex-message e))
        nil))))

(defn persist-claim-set!
  "Persist a claim-set sidecar memory entry tagged
     [\"claim-set\" \"parent:<wrap-id>\" \"parent-kind:<kind>\" \"saa-reconcile\"]
   with content (pr-str {:claims claims}), then emit:
     <claim-set-id> -:derived-from-> <wrap-id>

   `wrap-id-kind` is `:placeholder` (default — wrap-id is a session-id and
   needs later rewrite via rewrite-claim-set-parent!) or `:canonical`
   (wrap-id IS the persisted wrap memory id).

   Returns the claim-set memory id, or nil on any failure / empty input."
  ([wrap-id claims project-id]
   (persist-claim-set! wrap-id claims project-id :placeholder))
  ([wrap-id claims project-id wrap-id-kind]
   (when (and wrap-id (seq claims))
     (rescue nil
       (let [kind-tag (case wrap-id-kind
                        :canonical canonical-tag
                        placeholder-tag)
             content  (pr-str {:claims (vec claims)})
             entry    {:type     :snippet
                       :content  content
                       :tags     ["claim-set"
                                  (str "parent:" wrap-id)
                                  kind-tag
                                  "saa-reconcile"]
                       :duration :long}
             cs-id    (index-memory-entry! entry project-id)]
         (when cs-id
           (add-kg-edge! {:from       cs-id
                          :to         wrap-id
                          :relation   :derived-from
                          :scope      project-id
                          :confidence 1.0}))
         cs-id)))))

;; =============================================================================
;; emit-supersedes! — link old wrap to new wrap when older claim resolved
;; =============================================================================

(defn- query-prior-claim-sets
  "Return up to N prior claim-sets in the same project, excluding the current
   wrap's own claim-set (matched by parent:<wrap-id> tag)."
  [project-id current-wrap-id]
  (rescue []
    (when-let [query-fn (resolve/try-resolve-sym
                         'hive-mcp.vectordb.facade/query-entries)]
      (let [self-tag (when current-wrap-id (str "parent:" current-wrap-id))]
        (->> (query-fn :type "snippet"
                       :tags ["claim-set"]
                       :project-id project-id
                       :limit max-prior-claim-sets-scanned)
             (remove (fn [e]
                       (and self-tag
                            (some #(= (str %) self-tag) (:tags e)))))
             vec)))))

(defn- claim-set-claims
  "Read {:claims [...]} from a claim-set entry's content. Returns [] on parse
   failure."
  [entry]
  (rescue []
    (let [parsed (edn/read-string {:default (fn [_ v] v)}
                                  (str (:content entry)))]
      (vec (or (:claims parsed) [])))))

(defn- claim-set-parent-wrap-id
  "Extract <wrap-id> from a 'parent:<wrap-id>' tag. Returns nil when absent."
  [entry]
  (some (fn [tag]
          (let [s (str tag)]
            (when (str/starts-with? s "parent:")
              (subs s (count "parent:")))))
        (:tags entry)))

(defn- titles-match?
  "Case- + whitespace-insensitive title comparison."
  [a b]
  (and (string? a) (string? b)
       (= (str/lower-case (str/trim a))
          (str/lower-case (str/trim b)))))

(defn- try-reconcile
  "Attempt to call hive-knowledge.catchup.reconciliation/reconcile-claims.
   Step-2 reconciler may not exist yet — guarded with try-resolve so its
   absence is benign.

   Returns whatever the reconciler returns (expected: a map keyed by claim
   or claim/id with :active|:resolved|:stale|:unknown values), or nil."
  [claims project-id]
  (when-let [f (resolve/try-resolve-sym
                'hive-knowledge.catchup.reconciliation/reconcile-claims)]
    (rescue nil (f claims {:project-id project-id}))))

(defn- claim-resolved?
  "Whether a prior claim's referent is now resolved per the step-2 reconciler.
   When the reconciler is absent or returns nil, treat as unknown (no edge)."
  [reconcile-results claim]
  (let [state (when (map? reconcile-results)
                (or (get reconcile-results claim)
                    (get reconcile-results (:claim/id claim))))]
    (= state :resolved)))

(defn emit-supersedes!
  "For each new claim, scan up to `max-prior-claim-sets-scanned` prior
   claim-sets in the same project. When an older claim has the same
   :claim/title AND is now :resolved per the step-2 reconciler, emit:

     <old-wrap-id> -:supersedes-> <new-wrap-id>

   Idempotency: caller is expected to gate via knowledge-graph.edges/find-edge
   if duplicate-edge concern arises (currently driven by add-edge! impl).

   Returns the count of edges emitted. When step-2 reconciler is absent OR
   no priors match, returns 0 (conservative: never invents resolution
   evidence)."
  [claims project-id new-wrap-id]
  (rescue 0
    (if (or (empty? claims) (nil? new-wrap-id))
      0
      (let [priors     (query-prior-claim-sets project-id new-wrap-id)
            recon      (try-reconcile claims project-id)
            new-titles (set (keep :claim/title claims))]
        (if (or (nil? recon) (empty? priors) (empty? new-titles))
          0
          (->> priors
               (keep (fn [prior-cs]
                       (let [old-wrap-id  (claim-set-parent-wrap-id prior-cs)
                             prior-claims (claim-set-claims prior-cs)
                             matches      (filter (fn [pc]
                                                    (and (claim-resolved? recon pc)
                                                         (some #(titles-match?
                                                                 (:claim/title pc) %)
                                                               new-titles)))
                                                  prior-claims)]
                         (when (and old-wrap-id (seq matches))
                           (add-kg-edge! {:from       old-wrap-id
                                          :to         new-wrap-id
                                          :relation   :supersedes
                                          :scope      project-id
                                          :confidence 0.8})))))
               (filter some?)
               count))))))

;; =============================================================================
;; Orchestrator — called from crystal/synthesis after wrap content is built
;; =============================================================================

(defn extract-and-persist-claims!
  "Full pipeline: extract-claims → persist-claim-set! → emit-supersedes!

   Wrapped in rescue so the wrap path never fails on claim-extract failure.
   Designed to be called asynchronously (future) from synthesize-wrap so
   the wrap return is not blocked on the claim LLM call.

   Inputs:
     wrap-content   — synthesized markdown content
     wrap-id        — id used as parent anchor for the claim-set (memory tag
                      \"parent:<wrap-id>\" + :derived-from KG edge target).
                      May be the canonical wrap memory id when known, or
                      a session-id placeholder when called pre-persist.
     project-id     — current project scope, may be nil
     wrap-id-kind   — `:placeholder` (default) or `:canonical`. Drives the
                      `parent-kind:*` tag so unrewritten placeholders are
                      detectable via find-placeholder-claim-sets.

   Returns: {:claims-count :claim-set-id :supersedes-count :wrap-id-kind}
            or nil when extraction yielded no claims / pipeline failed."
  ([wrap-content wrap-id project-id]
   (extract-and-persist-claims! wrap-content wrap-id project-id :placeholder))
  ([wrap-content wrap-id project-id wrap-id-kind]
   (rescue nil
     (let [claims (extract-claims wrap-content wrap-id)]
       (when (seq claims)
         (let [cs-id (persist-claim-set! wrap-id claims project-id wrap-id-kind)
               ;; Defer emit-supersedes! when the wrap-id is a placeholder —
               ;; otherwise the KG fills with :supersedes edges pointing AT
               ;; session-ids, never the canonical wrap. The rewrite pass
               ;; (rewrite-claim-set-parent!) re-runs emit-supersedes! once
               ;; the canonical wrap-id is known.
               canonical? (= wrap-id-kind :canonical)
               n-sup (if canonical?
                       (emit-supersedes! claims project-id wrap-id)
                       0)]
           (log/info "claims pipeline:"
                     (count claims) "claims,"
                     "claim-set-id:" cs-id ","
                     "supersedes-edges:" (if canonical? n-sup "deferred")
                     ", wrap-id-kind:" wrap-id-kind)
           {:claims-count        (count claims)
            :claim-set-id        cs-id
            :supersedes-count    n-sup
            :supersedes-deferred (not canonical?)
            :wrap-id-kind        wrap-id-kind}))))))

;; =============================================================================
;; Placeholder detection + rewrite (closes the wrap-id rewrite landmine)
;; =============================================================================
;;
;; The wrap-time pipeline anchors claim-sets to a session-id placeholder
;; because the canonical wrap memory id is not minted until upstream
;; persistence completes. Without a rewrite step the parent: tag and the
;; :derived-from edge stay pointed at the session-id forever — silently
;; wrong provenance. The functions below give the upstream wrap-persist
;; hook a primitive to fix it AND make orphan placeholders detectable.

(defn placeholder-tag?
  "True when `tag` is the string marker for an unrewritten placeholder."
  [tag]
  (= placeholder-tag (str tag)))

(defn placeholder-claim-set?
  "True when `entry` is a claim-set memory whose parent: anchor is still a
   session-id placeholder (i.e. tagged with `placeholder-tag`)."
  [entry]
  (boolean (some placeholder-tag? (:tags entry))))

(defn find-placeholder-claim-sets
  "Return every persisted claim-set in `project-id` still tagged with
   `parent-kind:placeholder`. Designed to be called from catchup so the
   coordinator can surface unrewritten parents (or trigger a sweep
   rewrite once canonical wrap-ids become known).

   Returns []. Never throws.

   `opts` keys (all optional):
     :limit  — max claim-sets to scan; defaults to max-prior-claim-sets-scanned
              capped at 200 to bound work."
  ([project-id] (find-placeholder-claim-sets project-id {}))
  ([project-id opts]
   (rescue []
     (when-let [query-fn (resolve/try-resolve-sym
                          'hive-mcp.vectordb.facade/query-entries)]
       (let [lim (min 200 (or (:limit opts) max-prior-claim-sets-scanned))]
         (->> (query-fn :type "snippet"
                        :tags ["claim-set" placeholder-tag]
                        :project-id project-id
                        :limit lim)
              (filter placeholder-claim-set?)
              vec))))))

(defn- swap-parent-tag
  "Replace the `parent:<old>` tag with `parent:<new>` and the placeholder
   marker with the canonical marker. Other tags pass through untouched."
  [tags old-wrap-id new-wrap-id]
  (let [old-anchor (str "parent:" old-wrap-id)
        new-anchor (str "parent:" new-wrap-id)]
    (mapv (fn [t]
            (let [s (str t)]
              (cond
                (= s old-anchor)   new-anchor
                (= s placeholder-tag) canonical-tag
                :else              s)))
          tags)))

(defn- update-memory-tags!
  "Replace the tags vector on an existing memory entry. Returns true on
   success, false on any failure. Resolves via try-resolve-sym so this ns
   stays decoupled from hive-mcp at compile time."
  [entry-id new-tags]
  (boolean
    (when-let [update-fn (resolve/try-resolve-sym
                          'hive-mcp.tools.memory.crud.retrieve/handle-update-tags)]
      (rescue false
        (update-fn {:id entry-id :tags new-tags})
        true))))

(defn- remove-kg-edge!
  "Remove the KG edge {from→to relation}. Returns true on success.
   Step 1 looks up the edge id via find-edge; step 2 calls remove-edge!.
   Both indirected via try-resolve-sym for runtime decoupling."
  [{:keys [from to relation]}]
  (boolean
    (when-let [find-fn (resolve/try-resolve-sym
                        'hive-mcp.knowledge-graph.edges/find-edge)]
      (when-let [remove-fn (resolve/try-resolve-sym
                            'hive-mcp.knowledge-graph.edges/remove-edge!)]
        (rescue false
          (when-let [eid (:id (find-fn {:from from :to to :relation relation}))]
            (remove-fn eid)
            true))))))

(defn rewrite-claim-set-parent!
  "Re-anchor a claim-set from a placeholder wrap-id (session-id) to the
   canonical wrap memory id. Idempotent: if the claim-set is already
   tagged `parent-kind:canonical`, returns {:rewritten? false :reason
   :already-canonical}.

   Steps (best-effort, each rescued):
     1. Replace parent:<old> tag and swap placeholder→canonical marker.
     2. Add a fresh :derived-from edge claim-set → new-wrap-id.
     3. Remove the stale :derived-from edge claim-set → old-wrap-id (if any).

   Inputs:
     claim-set-entry  — the claim-set memory entry map (must include :id,
                        :tags). Caller fetches via memory.search/get.
     new-wrap-id      — canonical wrap memory id.
     project-id       — scope for the new KG edge.

   Returns:
     {:rewritten? true|false
      :claim-set-id <id>
      :old-wrap-id  <id or nil>
      :new-wrap-id  <id>
      :reason       <keyword when not rewritten>}"
  [claim-set-entry new-wrap-id project-id]
  (rescue {:rewritten? false :reason :exception}
    (let [cs-id     (:id claim-set-entry)
          tags      (vec (:tags claim-set-entry))
          old-wrap  (claim-set-parent-wrap-id claim-set-entry)
          base-out  {:rewritten?    false
                     :claim-set-id  cs-id
                     :old-wrap-id   old-wrap
                     :new-wrap-id   new-wrap-id}]
      (cond
        (nil? cs-id)                       (assoc base-out :reason :no-claim-set-id)
        (nil? new-wrap-id)                 (assoc base-out :reason :no-new-wrap-id)
        (= old-wrap new-wrap-id)           (assoc base-out :reason :no-op)
        (not (placeholder-claim-set? claim-set-entry))
                                           (assoc base-out :reason :already-canonical)
        :else
        (let [new-tags (swap-parent-tag tags old-wrap new-wrap-id)
              tags-ok? (update-memory-tags! cs-id new-tags)]
          (when tags-ok?
            (add-kg-edge! {:from       cs-id
                           :to         new-wrap-id
                           :relation   :derived-from
                           :scope      project-id
                           :confidence 1.0})
            (when old-wrap
              (remove-kg-edge! {:from cs-id :to old-wrap :relation :derived-from})))
          ;; Now that the canonical wrap-id is known, run the deferred
          ;; supersedes pass. emit-supersedes! is rescued so a failure here
          ;; doesn't roll back the tag rewrite (which already succeeded).
          (let [n-sup (if tags-ok?
                        (emit-supersedes! (claim-set-claims claim-set-entry)
                                          project-id new-wrap-id)
                        0)]
            (assoc base-out
                   :rewritten?       tags-ok?
                   :supersedes-count n-sup
                   :reason           (when-not tags-ok? :tag-update-failed))))))))

(defn rewrite-placeholder-claim-sets-for-session!
  "Find every placeholder claim-set anchored to `session-id` in
   `project-id` and rewrite each to the canonical `new-wrap-id`. Designed
   to be fired from the upstream wrap-persist site as a future once the
   canonical wrap memory id is minted.

   Race window: the wrap-time claim-extract pipeline is async (future)
   and may not yet have persisted its claim-set when this fn fires.
   Returns a structured result so the caller can decide whether to retry
   or rely on the catchup-time sweep via find-placeholder-claim-sets.

   Returns:
     {:session-id <id>
      :new-wrap-id <id>
      :scanned <n>
      :rewritten <n>
      :results [{...}]}"
  [session-id new-wrap-id project-id]
  (rescue {:session-id session-id :new-wrap-id new-wrap-id
           :scanned 0 :rewritten 0 :results []
           :error :exception}
    (let [parent-tag (str "parent:" session-id)
          query-fn   (resolve/try-resolve-sym
                       'hive-mcp.vectordb.facade/query-entries)
          candidates (when query-fn
                       (->> (query-fn :type "snippet"
                                      :tags ["claim-set" placeholder-tag parent-tag]
                                      :project-id project-id
                                      :limit max-prior-claim-sets-scanned)
                            (filter placeholder-claim-set?)
                            (filter (fn [e]
                                      (= session-id
                                         (claim-set-parent-wrap-id e))))
                            vec))
          results (mapv #(rewrite-claim-set-parent! % new-wrap-id project-id)
                        (or candidates []))
          n-rew   (count (filter :rewritten? results))]
      (log/info "rewrite-placeholder-claim-sets-for-session!"
                "session:" session-id
                "→ new-wrap-id:" new-wrap-id
                "scanned:" (count (or candidates []))
                "rewritten:" n-rew)
      {:session-id  session-id
       :new-wrap-id new-wrap-id
       :scanned     (count (or candidates []))
       :rewritten   n-rew
       :results     results})))

;; =============================================================================
;; Contracts
;; =============================================================================
;; Every side-effecting fn here rescues to a fallback value, so the contracts
;; promise the fallback shape too: the wrap path never sees a throw.

(def ^:private ClaimsIn
  "Claims as the writers read them: any seq of claim maps, nil counting as none."
  [:maybe [:sequential :map]])

(m/=> extract-claims
      [:function
       [:=> [:cat [:maybe :string]] ls/Claims]
       [:=> [:cat [:maybe :string] :any] ls/Claims]
       [:=> [:cat [:maybe :string] :any ls/SynthesisDeps] ls/Claims]])

(m/=> persist-claim-set!
      [:function
       [:=> [:cat :any ClaimsIn :any] [:maybe :string]]
       [:=> [:cat :any ClaimsIn :any :any] [:maybe :string]]])

(m/=> emit-supersedes! [:=> [:cat ClaimsIn :any :any] nat-int?])

(m/=> extract-and-persist-claims!
      [:function
       [:=> [:cat [:maybe :string] :any :any] ls/ClaimsPipelineResult]
       [:=> [:cat [:maybe :string] :any :any :any] ls/ClaimsPipelineResult]])

(m/=> placeholder-tag? [:=> [:cat :any] :boolean])

(m/=> placeholder-claim-set? [:=> [:cat ls/ClaimSetEntry] :boolean])

(m/=> find-placeholder-claim-sets
      [:function
       [:=> [:cat :any] [:vector :map]]
       [:=> [:cat :any [:maybe [:map [:limit {:optional true} [:maybe nat-int?]]]]]
        [:vector :map]]])

(m/=> rewrite-claim-set-parent!
      [:=> [:cat ls/ClaimSetEntry :any :any] ls/RewriteResult])

(m/=> rewrite-placeholder-claim-sets-for-session!
      [:=> [:cat :any :any :any] ls/SessionRewriteResult])

(comment
  ;; Smoke test (manual wrap):
  ;; 1. Trigger /wrap on a session with at least one open-question or blocker.
  ;; 2. Inspect memory:
  ;;    (mcp_memory query :tags [\"claim-set\"] :limit 5)
  ;;    Expect a sidecar entry tagged
  ;;      [\"claim-set\" \"parent:<wrap-id>\" \"saa-reconcile\" ...].
  ;; 3. Inspect KG:
  ;;    (mcp_hive kg edges :from <claim-set-id>)
  ;;    Expect :derived-from → <wrap-id>.
  )
