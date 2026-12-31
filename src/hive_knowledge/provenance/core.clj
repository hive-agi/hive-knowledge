;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.provenance.core
  "IO boundary for file-level KG provenance.

   Orchestrates: git diff -> structural diff -> memory entry + edges.
   IO Sandwich: git-read (Action) -> structural-diff (Calculation) -> store (Action).

   Registry keys: :fp/capture, :ch/e (crystal hook).
   DDD: Application service layer — coordinates IO and delegates to capture.clj.

   Branch-aware: When *ling-id* is bound (from yggdrasil), provenance
   entries are tagged with branch:<name> and ling:<id> for lineage tracking."
  (:require [hive-knowledge.provenance.capture :as capture]
            [hive-shape.parse :as parse]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-dsl.result :refer [rescue]]
            [hive-dsl.resolve :refer [try-resolve]]))

;; =============================================================================
;; Configuration
;; =============================================================================

(def ^:private ^:const max-files-per-run
  "Maximum files to process per provenance capture run."
  20)

(def ^:private ^:const default-duration
  "Duration tier for provenance notes."
  "medium")

;; =============================================================================
;; Git IO Helpers (Action layer)
;; =============================================================================

(def ^:private shell-timeout-ms
  "Wall budget for one git call. git diff / show / rev-parse answer in well
   under a second; anything past this is a hung child."
  30000)

(defn- run-bounded
  "Run ARGS in DIR with a wall budget of TIMEOUT-MS. Returns trimmed stdout on
   exit 0, nil otherwise (non-zero exit, timeout, or exception).

   stdout is drained on its own thread and every wait is bounded: reading a
   child's stdout to EOF blocks until the LAST holder of the write end closes
   it, so a command that leaves a background process behind would otherwise
   hang the caller forever."
  [dir timeout-ms args]
  (try
    (let [pb   (doto (ProcessBuilder. ^java.util.List (vec args))
                 (.directory (java.io.File. (str dir)))
                 (.redirectErrorStream false)
                 (.redirectError java.lang.ProcessBuilder$Redirect/DISCARD))
          proc (.start pb)
          out  (future (slurp (.getInputStream proc)))
          done? (.waitFor proc (long timeout-ms) java.util.concurrent.TimeUnit/MILLISECONDS)]
      (if-not done?
        (do (.destroyForcibly proc)
            (future-cancel out)
            (log/debug "Shell exec timed out:" (first args) timeout-ms "ms")
            nil)
        (let [stdout (deref out 1000 ::pending)]
          (when (= ::pending stdout)
            (future-cancel out))
          (when (and (zero? (.exitValue proc)) (string? stdout))
            (str/trim stdout)))))
    (catch Exception e
      (log/debug "Shell exec failed:" (.getMessage e))
      nil)))

(defn- shell-exec
  "Execute a shell command in a directory. Returns stdout string or nil on
   error or after shell-timeout-ms. Never blocks on an inherited stdout."
  [dir & args]
  (run-bounded dir shell-timeout-ms args))

(defn- git-diff-files
  "Get list of .clj files changed between HEAD~1 and HEAD.

   Input:  directory — project root path
   Output: [relative-path-strings] or []"
  [directory]
  (if-let [output (shell-exec directory
                              "git" "diff" "--name-only" "--diff-filter=ACMRD"
                              "HEAD~1" "HEAD" "--" "*.clj" "*.cljs" "*.cljc")]
    (if (str/blank? output)
      []
      (str/split-lines output))
    []))

(defn- git-show-file
  "Retrieve file contents at HEAD~1.

   Input:  directory — project root path
           file-path — relative file path
   Output: source string or nil (file didn't exist at HEAD~1)"
  [directory file-path]
  (shell-exec directory "git" "show" (str "HEAD~1:" file-path)))

(defn- git-head-sha
  "Get short SHA of HEAD commit.

   Input:  directory — project root path
   Output: short SHA string or \"unknown\""
  [directory]
  (or (shell-exec directory "git" "rev-parse" "--short" "HEAD")
      "unknown"))

;; =============================================================================
;; Storage IO Helpers (Action layer)
;; =============================================================================

(defn- current-ling-context
  "Resolve current ling-id and branch from yggdrasil dynamic var.
   Returns {:ling-id str :branch-name kw} or nil."
  []
  (rescue nil
    (when-let [ling-id-var (try-resolve 'hive-knowledge.graph.kg-vcs/*ling-id*)]
          (when-let [lid (deref ling-id-var)]
            (let [checkout-fn (try-resolve 'hive-knowledge.graph.kg-vcs/checkout-ling)
                  branch (when checkout-fn (checkout-fn lid))]
              {:ling-id lid :branch-name branch})))))

(defn- store-provenance-entry!
  "Store a provenance note via the active vector-store backend (Milvus facade).

   Returns entry-id or nil on failure."
  [{:keys [content tags project-id]}]
  (try
    (when-let [index! (try-resolve 'hive-mcp.vectordb.facade/index-memory-entry!)]
      (let [content-hash-fn (try-resolve 'hive-mcp.vectordb.facade/content-hash)
            duration-fn (try-resolve 'hive-mcp.tools.memory.duration/calculate-expires)]
        (index! {:type "note"
                 :content content
                 :tags tags
                 :duration default-duration
                 :expires (if duration-fn (or (duration-fn default-duration) "") "")
                 :project-id project-id
                 :content-hash (when content-hash-fn (content-hash-fn content))})))
    (catch Exception e
      (log/warn "Failed to store provenance entry:" (.getMessage e))
      nil)))

(defn- ensure-disc!
  "Get or create a disc entity for a file path. Updates content-hash and git-commit.

   Returns disc map or nil.
   When called within conn/with-tx-batch, transact! calls accumulate
   into the outer batch for a single write."
  [file-path project-id _git-sha]
  (try
    (when-let [touch! (try-resolve 'hive-mcp.knowledge-graph.disc.crud/touch-disc!)]
      (touch! file-path :project-id project-id))
    (catch Exception e
      (log/debug "Failed to ensure disc for" file-path ":" (.getMessage e))
      nil)))

(defn- add-provenance-edge!
  "Create a KG edge. Returns edge-id or nil."
  [params]
  (try
    (when-let [add-edge! (try-resolve 'hive-mcp.knowledge-graph.edges/add-edge!)]
      (add-edge! params))
    (catch Exception e
      (log/debug "Failed to add provenance edge:" (.getMessage e))
      nil)))

;; =============================================================================
;; Main Pipeline (:fp/capture)
;; =============================================================================

(defn capture-file-provenance!
  "Capture structural provenance for files changed in the last commit.

   IO Sandwich pipeline per file:
   1. git show HEAD~1:file -> old-source (nil if new)
   2. slurp file -> new-source (nil if deleted)
   3. capture/structural-diff old new -> diff
   4. Skip if not structurally-significant?
   5. capture/format-provenance-content -> content
   6. store-provenance-entry! -> entry-id
   7. ensure-disc! -> update disc
   8. Edge: entry-id --applies-to--> file-path (disc)
   9. Edge: entry-id --derived-from--> each accessed decision/axiom

   Input: {:keys [directory project-id decision-ids max-files]
           :or {max-files 20}}
   Output: {:files-captured n :files-skipped n :entries [entry-ids]
            :edges-created n :errors []}

   Registry key: :fp/capture"
  [{:keys [directory project-id decision-ids max-files]
    :or {max-files max-files-per-run}}]
  (let [dir (str directory)
        git-sha (git-head-sha dir)
        session-date (str (java.time.LocalDate/now))
        changed-files (take max-files (git-diff-files dir))
        ;; Resolve ling context for branch-aware tagging
        ling-ctx (current-ling-context)
        ;; Batch-coalesce all KG writes in the reduce into one transact!
        with-tx-batch-fn (try-resolve 'hive-mcp.knowledge-graph.connection/with-tx-batch-fn)
        reduce-fn
        (fn []
          (reduce
           (fn [acc rel-path]
             (try
               (let [abs-path (str dir "/" rel-path)
                     old-source (git-show-file dir rel-path)
                     new-source (when (.exists (java.io.File. abs-path))
                                  (slurp abs-path))
                     diff (capture/structural-diff old-source new-source)]
                 (if-not (capture/structurally-significant? diff)
                   (update acc :files-skipped inc)
                   (let [ns-name (some-> (or new-source old-source)
                                         parse/file-outline
                                         :ns)
                         content (capture/format-provenance-content rel-path diff ns-name git-sha)
                         base-tags (capture/provenance-tags rel-path ns-name project-id session-date)
                         ;; Branch-aware: add ling/branch tags when in ling context
                         tags (cond-> base-tags
                                (:ling-id ling-ctx)
                                (conj (str "ling:" (:ling-id ling-ctx)))
                                (:branch-name ling-ctx)
                                (conj (str "branch:" (name (:branch-name ling-ctx)))))
                         entry-id (store-provenance-entry!
                                   {:content content :tags tags :project-id project-id})]
                     (if-not entry-id
                       (update acc :errors conj {:file rel-path :error "store-failed"})
                       (let [_ (ensure-disc! rel-path project-id git-sha)
                             applies-edge (add-provenance-edge!
                                           {:from entry-id
                                            :to rel-path
                                            :relation :applies-to
                                            :scope project-id
                                            :created-by "file-provenance"
                                            :source-type :automated})
                             derived-edges (when (seq decision-ids)
                                             (mapv (fn [dec-id]
                                                     (add-provenance-edge!
                                                      {:from entry-id
                                                       :to dec-id
                                                       :relation :derived-from
                                                       :scope project-id
                                                       :created-by "file-provenance"
                                                       :source-type :automated}))
                                                   decision-ids))
                             edge-count (+ (if applies-edge 1 0)
                                           (count (filter some? (or derived-edges []))))]
                         (-> acc
                             (update :files-captured inc)
                             (update :entries conj entry-id)
                             (update :edges-created + edge-count)))))))
               (catch Exception e
                 (log/warn "Provenance capture failed for" rel-path ":" (.getMessage e))
                 (update acc :errors conj {:file rel-path :error (.getMessage e)}))))
           {:files-captured 0 :files-skipped 0 :entries [] :edges-created 0 :errors []}
           changed-files))
        results (if with-tx-batch-fn
                  (with-tx-batch-fn reduce-fn)
                  (reduce-fn))]
    (log/info "File provenance captured:" (:files-captured results) "files,"
              (:edges-created results) "edges," (:files-skipped results) "skipped")
    results))

;; =============================================================================
;; Crystal Hook Wrapper (:ch/e)
;; =============================================================================

(defn process-file-provenance
  "Crystal hook wrapper for file provenance capture.

   Extracts context from harvested session data and delegates to
   capture-file-provenance!.

   Input: {:keys [directory project-id harvested]}
   Output: {:files-captured n ...}

   Registry key: :ch/e"
  [{:keys [directory project-id harvested]}]
  (try
    (let [;; Extract decision/axiom IDs from the harvested memory-ids-accessed
          memory-ids (or (:memory-ids-accessed harvested) [])
          decision-ids (when (seq memory-ids)
                         ;; Pass accessed memory IDs as potential decision links
                         (vec (take 10 memory-ids)))]
      (capture-file-provenance!
       {:directory directory
        :project-id project-id
        :decision-ids decision-ids}))
    (catch Exception e
      (log/warn "process-file-provenance failed:" (.getMessage e))
      {:files-captured 0 :error (.getMessage e)})))
