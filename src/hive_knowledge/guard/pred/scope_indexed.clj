;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.scope-indexed
  "`:pred/scope-indexed` and `:pred/scope-unindexed`: a harness `Grep` or
   `Glob` over SOURCE in a tree carto has (or has not) indexed.

   A search is source-shaped when it is narrowed to source files (`glob`,
   `type`, or a `Glob` `pattern` naming a source extension, by
   `:match/source-re`) or not narrowed at all. A search narrowed to anything
   else (`*.md`, `type yaml`) is not, and matches neither predicate.

   The search root is the input's `path`, else the event's `:cwd`. Its scope
   is the `:project-id` of the nearest `.hive-project.edn` at or above the
   root, after a linked worktree is mapped onto its main checkout.

     :pred/scope-indexed    source-shaped AND carto answers that the scope
                            has indexed forms: carto can answer, so deny.
     :pred/scope-unindexed  source-shaped AND carto answers that it has none:
                            carto cannot answer yet, so warn (scan it).

   Neither fires when carto cannot say (hive-carto absent, the probe threw,
   no manifest above the root): a guard must not deny on a question it could
   not ask. Total; never throws."
  (:require [clojure.string :as str]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.pred.project-scope :as ps]
            [malli.core :as m]))

;;; ---------------------------------------------------------------------------
;;; Value objects
;;; ---------------------------------------------------------------------------

(def default-source-re
  "Source extensions carto indexes, as a regex over a glob or type token."
  "\\.?(clj[csxdwr]?|cljel|cljrs|bb|go|rs|zig)\\b|^(clj|clojure|go|rust|zig)$")

(defn- field [m k] (or (get m k) (get m (name k))))

(defn- non-blank [s] (when (and (string? s) (not (str/blank? s))) s))

(defn- source-re [match-spec]
  (try (re-pattern (or (:match/source-re match-spec) default-source-re))
       (catch Exception _bad-regex (re-pattern default-source-re))))

(defn narrowing
  "The tokens a search input narrows its files by: Grep's `glob` and `type`,
   and a Glob's `pattern`."
  [tool input]
  (let [ks (if (= "Glob" tool) [:pattern] [:glob :type])]
    (into [] (keep #(non-blank (field input %))) ks)))

(m/=> narrowing [:=> [:cat :any :map] [:vector :string]])

(defn source-shaped?
  "True when the search is unnarrowed or narrowed to source. Pure."
  [tool input match-spec]
  (let [toks (narrowing tool input)]
    (or (empty? toks)
        (boolean (some #(re-find (source-re match-spec) %) toks)))))

(m/=> source-shaped? [:=> [:cat :any :map :map] :boolean])

(defn search-root
  "The absolute directory the search runs in, or nil."
  [event home]
  (let [cwd  (some-> (non-blank (:cwd event)) (ps/absolute nil home))
        path (non-blank (field (or (:tool/input event) {}) :path))]
    (if path (ps/absolute path cwd home) cwd)))

(m/=> search-root [:=> [:cat :map :any] [:maybe :string]])

;;; ---------------------------------------------------------------------------
;;; Pure: judging, over injected lookups
;;; ---------------------------------------------------------------------------

(defn scope-of
  "The project id the search root belongs to, or nil. `fx` supplies
   :manifest-at, :checkout-of and :home."
  [event {:keys [manifest-at checkout-of home] :or {checkout-of identity}}]
  (some-> (search-root event home)
          checkout-of
          (ps/manifests-above manifest-at)
          first
          second
          :project-id))

(m/=> scope-of [:=> [:cat :map :map] :any])

(defn indexed-state
  "What carto says of the event's search: :indexed, :unindexed, or nil when
   the search is not source-shaped or carto cannot say. `fx` adds
   :indexed? (scope -> true | false | nil) to `scope-of`'s lookups."
  [event match-spec {:keys [indexed?] :as fx}]
  (try
    (let [tool  (str (:tool/name event))
          input (or (:tool/input event) {})]
      (when (source-shaped? tool input match-spec)
        (when-let [scope (scope-of event fx)]
          (case (indexed? scope)
            true  :indexed
            false :unindexed
            nil))))
    (catch Exception _could-not-judge nil)))

(m/=> indexed-state [:=> [:cat :map :map :map] [:maybe [:enum :indexed :unindexed]]])

;;; ---------------------------------------------------------------------------
;;; Boundary: hive-carto, soft-resolved
;;; ---------------------------------------------------------------------------

(def ^:private carto-probe-sym
  'hive-carto.cartography.handlers.kg-queries/scope-indexed?)

(defn carto-indexed?
  "hive-carto's own probe for `scope`: true, false, or nil when hive-carto is
   not on the classpath or the probe could not run."
  [scope]
  (try
    (when-let [probe (requiring-resolve carto-probe-sym)]
      (let [v (probe {:scope scope})]
        (when (boolean? v) v)))
    (catch Throwable _carto-absent nil)))

(m/=> carto-indexed? [:=> [:cat :any] [:maybe :boolean]])

(def ^:private ttl-ms 60000)

(defonce ^:private probe-cache (atom {}))

(defn cached-indexed?
  "`carto-indexed?`, cached per scope for a minute. A nil answer is not
   cached, so a store that comes up is seen at the next call."
  [scope]
  (let [now (System/currentTimeMillis)
        {:keys [at v]} (get @probe-cache scope)]
    (if (and at (< (- now at) ttl-ms))
      v
      (let [v (carto-indexed? scope)]
        (when (some? v) (swap! probe-cache assoc scope {:at now :v v}))
        v))))

(m/=> cached-indexed? [:=> [:cat :any] [:maybe :boolean]])

(defn carto-fx
  "The lookups `indexed-state` needs, against the filesystem and hive-carto."
  []
  {:manifest-at ps/read-manifest
   :checkout-of ps/main-checkout
   :indexed?    cached-indexed?
   :home        (System/getProperty "user.home")})

(m/=> carto-fx [:=> [:cat] :map])

(defn make-preds
  "{pred-key pred-fn} over `fx-fn`, (fn [] -> fx). The port lets a test
   stub the filesystem and carto instead of depending on the machine's."
  [fx-fn]
  {:pred/scope-indexed   (fn [event match-spec]
                           (= :indexed (indexed-state event match-spec (fx-fn))))
   :pred/scope-unindexed (fn [event match-spec]
                           (= :unindexed (indexed-state event match-spec (fx-fn))))})

(m/=> make-preds [:=> [:cat ifn?] [:map-of :keyword ifn?]])

;; The shipped preds are named fns that read `carto-fx` at call time, exactly as
;; `(make-preds carto-fx)` does, so the registry can hold their VARS and follow a
;; hot reload of this namespace. `make-preds` stays for tests that stub the port.

(defn pred-scope-indexed
  "`:pred/scope-indexed` over the live filesystem and hive-carto."
  [event match-spec]
  (= :indexed (indexed-state event match-spec (carto-fx))))

(defn pred-scope-unindexed
  "`:pred/scope-unindexed` over the live filesystem and hive-carto."
  [event match-spec]
  (= :unindexed (indexed-state event match-spec (carto-fx))))

(defn register-preds!
  "Install `:pred/scope-indexed` and `:pred/scope-unindexed` in the guard
   registry, as vars. Idempotent."
  []
  (gm/register-pred! :pred/scope-indexed #'pred-scope-indexed)
  (gm/register-pred! :pred/scope-unindexed #'pred-scope-unindexed))

(m/=> pred-scope-indexed [:=> [:cat :map :map] :boolean])
(m/=> pred-scope-unindexed [:=> [:cat :map :map] :boolean])
(m/=> register-preds! [:=> [:cat] :any])
