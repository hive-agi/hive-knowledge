(ns hive-knowledge.role.memory-bundler
  "CatchupMemoryBundler — the `IMemoryBundler` concretion for RoleCards.

   Assembles the \"base + specific\" memory context a role carries onto a task,
   composing the two existing recall surfaces under one char budget:

     BASE      always-on, scope-piercing axioms/principles (+ conventions,
               decisions, sessions, recent-wraps, snippets, expiring), and
     SPECIFIC  role-tagged + task-semantic recall (seeded with the task, the
               selector's :tags as extra-tags, :queries as extra-queries).

   BASE and SPECIFIC entries are merged, deduped by `:id` (BASE wins on a
   collision since it is the richer hydrated entry), optionally narrowed to
   the selector's `:types`, then greedily rendered into a budget-trimmed
   `:text` block (id + type + per-entry-trimmed content). The char budget is
   `(:token-budget ctx)` (default 8000); `:token-estimate` is ~ chars / 4.

   FAIL-SOFT BY CONTRACT: `assemble` is a pure read that NEVER throws — every
   wrapped read is guarded and degrades to an empty bundle
   ({:entries [] :text \"\" :token-estimate 0}) on any failure or empty scope.

   Loadable leaf: recall surfaces are reached via `requiring-resolve` at call
   time; only the pure SPI leaves (`hive-contracts.role.ports` / `hive-contracts.role.card`)
   are required directly. Wraps a `defrecord` so the impl is plain data."
  (:require [hive-contracts.role.ports :as rp]
            [hive-contracts.role.card :as card]
            [clojure.string :as str]
            [malli.core :as m]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ^:private default-token-budget
  "Default char budget for the rendered bundle when ctx omits :token-budget.
   Chars, not LLM tokens — :token-budget is a char cap per the port contract."
  8000)

(def ^:private default-per-entry-content-cap
  "Per-entry content trim so one large entry can't monopolise the budget.
   The overall budget is still enforced by the greedy render loop."
  1500)

;;; ---------------------------------------------------------------------------
;;; Entry collection (each read fully guarded — assemble never throws)
;;; ---------------------------------------------------------------------------

(defn- base-entries
  "BASE: flatten the hydrated bucket map from query-catchup-bundle into a
   single seq of memory entries. Returns [] on any failure or empty scope."
  [project-id]
  (try
    (let [bundle ((requiring-resolve
                   'hive-mcp.tools.catchup.bundle/query-catchup-bundle)
                  project-id)]
      (vec (apply concat (vals (or bundle {})))))
    (catch Throwable _ [])))

(defn- hint-result->entries
  "Normalise an execute-all-hints result into a flat seq of memory entries.
   Pulls the directly-fetched :axioms + :entries (which carry :content) and
   flattens :search-results into preview-backed entries. Defensive on shape."
  [result]
  (let [direct   (concat (:axioms result) (:entries result))
        searched (->> (:search-results result)
                      (mapcat :results)
                      (keep (fn [r]
                              (when (:id r)
                                {:id      (:id r)
                                 :type    (:type r)
                                 :content (:preview r)
                                 :tags    []}))))]
    (vec (concat direct searched))))

(defn- specific-entries
  "SPECIFIC: role-tagged + task-semantic recall. Seeds generate-hints with the
   task and the selector's tags/queries, then resolves via execute-all-hints.
   Returns [] on any failure."
  [project-id selector ctx]
  (try
    (let [gen      (requiring-resolve 'hive-mcp.agent.hints/generate-hints)
          exec     (requiring-resolve 'hive-mcp.agent.hints/execute-all-hints)
          hints    (:memory-hints
                    (gen project-id
                         {:task          (:task ctx)
                          :extra-tags    (:tags selector)
                          :extra-queries (:queries selector)}))]
      (hint-result->entries (exec hints)))
    (catch Throwable _ [])))

;;; ---------------------------------------------------------------------------
;;; Merge / dedupe / type-filter / render
;;; ---------------------------------------------------------------------------

(defn- distinct-by-id
  "Dedupe entries by :id, keeping the FIRST occurrence (BASE wins). Entries
   with a nil :id are passed through untouched (never collapsed together)."
  [entries]
  (let [seen (volatile! #{})]
    (filterv (fn [e]
               (let [id (:id e)]
                 (cond
                   (nil? id)            true
                   (contains? @seen id) false
                   :else                (do (vswap! seen conj id) true))))
             entries)))

(defn- norm-type
  "Normalise a memory type (keyword or string) to a keyword for comparison."
  [t]
  (cond
    (keyword? t) t
    (string? t)  (keyword t)
    :else        nil))

(defn- filter-by-types
  "Narrow entries to the selector's :types (a vector of keywords). When no
   types are given, pass everything through."
  [entries types]
  (if (seq types)
    (let [wanted (set (keep norm-type types))]
      (filterv #(contains? wanted (norm-type (:type %))) entries))
    (vec entries)))

(defn- entry-block
  "Render one entry as `## <id> [<type>]\\n<content>`, content trimmed to cap."
  [entry per-entry-cap]
  (let [id      (:id entry)
        t       (some-> (:type entry) name)
        content (str (:content entry))
        trimmed (if (> (count content) per-entry-cap)
                  (subs content 0 per-entry-cap)
                  content)]
    (str "## " id (when t (str " [" t "]")) "\n" trimmed)))

(defn- render-and-trim
  "Greedily render entry blocks into one text, trimming TOTAL text to `budget`
   chars. Returns {:text <str> :entries [<entries that contributed>]}. A block
   that would overflow is truncated to the remaining room, included, and ends
   the render — so :entries and :text stay consistent and the cap is exact."
  [entries budget per-entry-cap]
  (loop [remaining (seq entries)
         acc       ""
         kept      []]
    (if (empty? remaining)
      {:text acc :entries kept}
      (let [e     (first remaining)
            sep   (if (str/blank? acc) "" "\n\n")
            block (str sep (entry-block e per-entry-cap))
            room  (- budget (count acc))]
        (cond
          (<= room 0)             {:text acc :entries kept}
          (<= (count block) room) (recur (next remaining)
                                         (str acc block)
                                         (conj kept e))
          :else                   {:text    (str acc (subs block 0 room))
                                   :entries (conj kept e)})))))

(def ^:private empty-bundle
  "The fail-soft / nothing-found return value."
  {:entries [] :text "" :token-estimate 0})

;;; ===========================================================================
;;; Concretion
;;; ===========================================================================

(defrecord CatchupMemoryBundler [opts]
  rp/IMemoryBundler

  (assemble [_ selector ctx]
    (try
      (let [budget    (or (:token-budget ctx)
                          (:default-token-budget opts)
                          default-token-budget)
            cap       (or (:per-entry-cap opts)
                          default-per-entry-content-cap)
            project   (:project-id ctx)
            base      (base-entries project)
            specific  (specific-entries project selector ctx)
            merged    (distinct-by-id (concat base specific))
            typed     (filter-by-types merged (:types selector))
            {:keys [text entries]} (render-and-trim typed budget cap)
            text      (or text "")]
        {:entries        entries
         :text           text
         :token-estimate (quot (count text) 4)})
      ;; Pure read, FAIL-SOFT: never propagate a read failure to the caller.
      (catch Throwable _ empty-bundle))))

(defn make-catchup-memory-bundler
  "Construct a `CatchupMemoryBundler` (`IMemoryBundler`).

   With no arg the bundler uses the built-in defaults (8000-char budget,
   1500-char per-entry content cap). Pass an `opts` map to tune them from
   config — recognised keys:
     :default-token-budget int  — char budget when ctx omits :token-budget,
     :per-entry-cap        int  — per-entry content trim length.
   `(:token-budget ctx)` on the assemble call still wins over
   `:default-token-budget`. A nil opts is treated as `{}`.

   Selectors are the `hive-contracts.role.card/MemorySelector` shape (the RoleCard
   `:role/memory` map); see `card/MemorySelector`."
  ([] (make-catchup-memory-bundler {}))
  ([opts] (->CatchupMemoryBundler (or opts {}))))

(m/=> make-catchup-memory-bundler [:function
                                    [:=> [:cat] [:fn #(satisfies? rp/IMemoryBundler %)]]
                                    [:=> [:cat [:maybe :map]] [:fn #(satisfies? rp/IMemoryBundler %)]]])

(def memory-selector-schema
  "The malli schema a `selector` passed to `assemble` is expected to match —
   the RoleCard `:role/memory` shape. Re-exported from `hive-contracts.role.card`
   so callers/tests can validate a selector against the same vocabulary the
   pure leaf defines. The bundler itself reads selectors leniently (every key
   optional; unknown keys ignored) and never validates/throws."
  card/MemorySelector)
