;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.agent.wrap-lifecycle
  "Extends wrap crystallization with addon-only post-crystallization ops.
   Applied via alter-var-root at addon init time.

   Core lifecycle (ch/a-e) runs inside crystallize-session via run-lifecycle-ops!.
   This wrapper adds addon-exclusive operations (parallel, 10s timeout):
   1. KG branch merge — merge ling branch to main if present
   2. KG snapshot — auto-snapshot if warranted (:yg/should-snap?)
   3. Emergence detection — create synthetic L3 nodes (:ge/detect-create!)

   Merges lifecycle stats into the crystallize response under :lifecycle key."
  (:require [clojure.data.json :as json]
            [hive-dsl.result :refer [rescue]]
            [taoensso.timbre :as log]
            [hive-knowledge.lifecycle.wrap-var :as wrap]
            [malli.core :as m]
            [hive-dsl.resolve :refer [try-resolve]]))

;; --- Infrastructure -----------------------------------------------------------

(defn- wrap-var!
  "Install a wrapper on `sym` through hive-knowledge.lifecycle.wrap-var, which
   stashes the unwrapped root so a hot reload re-wraps instead of skipping.
   wrapper-fn: (fn [original-fn] -> replacement-fn)."
  [sym meta-key wrapper-fn log-msg]
  (wrap/wrap-var! sym meta-key wrapper-fn log-msg))

;; --- Lifecycle operations (all non-fatal, bounded) ----------------------------

(defn- resolve-project-id [directory]
  (when-let [f (try-resolve 'hive-mcp.tools.memory.scope/get-current-project-id)]
    (f directory)))

(defn- run-branch-merge
  "Merge ling's KG branch back to main if one exists.
   Called before snapshot check so merged state is captured.
   Returns merge result map or nil."
  [agent-id]
  (when (and agent-id (not= agent-id "coordinator") (not= agent-id "unknown"))
    (when-let [merge-fn (try-resolve 'hive-knowledge.graph.kg-vcs/merge-ling!)]
      (let [result (merge-fn agent-id)]
        (when (:merged result)
          ;; Fire post-merge enrichment in background
          (when-let [enrich-fn (try-resolve 'hive-knowledge.graph.kg-vcs/post-merge-enrichment)]
            (future
              (try
                (enrich-fn {:ling-id agent-id
                            :diff (:diff result)
                            :branch-name (:branch-name result)})
                (catch Throwable t
                  (log/debug "post-merge enrichment failed:" (ex-message t)))))))
        result))))

(defn- run-snapshot-check
  "Check if KG state warrants a snapshot, create one if so.
   Constructs approximate harvested map from crystallize stats."
  [project-id wrap-data]
  (when-let [should? (try-resolve 'hive-knowledge.graph.kg-vcs/should-snapshot?)]
    (let [stats     (or (:stats wrap-data) {})
          harvested {:summary {:created-count  (or (:promoted stats) (:created stats) 0)
                               :progress-count (or (:progress-notes stats) 0)
                               :task-count     (or (:tasks stats) 0)
                               :commit-count   (or (:commits stats) 0)
                               :accessed-count (or (:accessed stats) 0)}}]
      (when (should? harvested)
        (when-let [backup-fn (try-resolve 'hive-mcp.tools.migration/cmd-backup)]
          (backup-fn {:scope :kg :project-id project-id}))))))

(defn- run-emergence [scope]
  (when-let [f (try-resolve 'hive-knowledge.graph.emergence/detect-and-create!)]
    (f {:scope scope})))

(defn- run-distill
  "Call a hive-knowledge.distill.live entry point by symbol (resolved now, so
   this namespace does not load the distill stage). Disabled distill config
   returns at once; see that namespace."
  [sym & args]
  (when-let [f (try-resolve sym)]
    (apply f args)))

(defn- run-post-wrap-lifecycle
  "Execute ADDON-ONLY lifecycle operations after crystallization.
   Core lifecycle (ch/a-e) already runs inside crystallize-session via
   run-lifecycle-ops! — we add branch-merge + snapshot + emergence here.

   Branch merge runs SYNCHRONOUSLY before snapshot (merged state must be
   captured). Snapshot is bounded (10s). Emergence is fire-and-forget
   because sig-index build takes ~60s on large KGs (109K+ edges).
   Emergence results are surfaced at next catchup instead."
  [project-id agent-id _directory wrap-data]
  (let [t0 (System/currentTimeMillis)
        ;; Branch merge runs synchronously — must complete before snapshot
        merge-result (rescue nil (run-branch-merge agent-id))]
    (when merge-result
      (log/info "wrap-lifecycle: branch merge result" merge-result))
    ;; Snapshot: bounded future (10s)
    (let [snap-fut (future
                     (try
                       (rescue nil (run-snapshot-check project-id wrap-data))
                       (catch Throwable t
                         (log/warn "wrap-lifecycle: snapshot failed" (ex-message t))
                         nil)))
          ;; Emergence: fire-and-forget (sig-index build ~60s on 2793+ nodes).
          ;; Results persist as synthetic L3 nodes in KG and are surfaced
          ;; during next catchup synthesis.
          _ (future
              (try
                (rescue nil (run-distill 'hive-knowledge.distill.live/begin-wrap!))
                (let [emrg (rescue nil (run-emergence project-id))]
                  (when emrg (log/info "wrap-lifecycle: emergence completed" emrg)))
                (rescue nil (run-distill 'hive-knowledge.distill.live/post-wrap-sweep! project-id))
                (catch Throwable t
                  (log/warn "wrap-lifecycle: emergence failed" (ex-message t)))))
          snap-result (deref snap-fut 10000 nil)
          ms (- (System/currentTimeMillis) t0)]
      (log/info "wrap-lifecycle: post-ops completed in" ms "ms"
                "snapshot:" (some? snap-result) "(emergence: background)")
      (cond-> {:emergence-note "running in background, results at next catchup"}
        merge-result (assoc :branch-merge merge-result)
        snap-result  (assoc :snapshot snap-result)))))

;; --- Response modification ----------------------------------------------------

(defn- enrich-wrap-response
  "Parse MCP response JSON, add :lifecycle key, re-encode."
  [response lifecycle]
  (rescue response
          (if (and (map? response)
                   (string? (:text response))
                   (not (:isError response)))
            (let [data     (json/read-str (:text response) :key-fn keyword)
                  enriched (assoc data :lifecycle lifecycle)]
              (assoc response :text (json/write-str enriched)))
            response)))

;; --- Wiring -------------------------------------------------------------------

(defn wrap-crystallize-with-lifecycle!
  "Wrap handle-wrap-crystallize to run lifecycle ops after crystallization.
   Handles nil, error, and skipped responses explicitly.
   Idempotent via metadata guard."
  []
  (wrap-var!
   'hive-mcp.tools.crystal/handle-wrap-crystallize
   ::lifecycle-wrapped?
   (fn [original-fn]
     (fn [params]
       (let [response (try (original-fn params)
                           (catch Throwable e
                             (log/error e "wrap-lifecycle: original-fn threw")
                             {:type "text"
                              :text (json/write-str {:error (ex-message e)})
                              :isError true}))]
         (log/debug "wrap-lifecycle: response shape"
                    {:type (type response) :keys (when (map? response) (keys response))
                     :isError (:isError response)})
         (cond
           ;; nil response — return explicit error
           (nil? response)
           {:type "text"
            :text (json/write-str {:error "wrap returned nil"
                                   :hint "check harvest logs"})
            :isError true}

           ;; Error response — pass through
           (:isError response)
           response

           ;; Normal response — run lifecycle + enrich
           (map? response)
           (rescue response
                   (let [directory  (:directory params)
                         agent-id   (or (:agent_id params) "coordinator")
                         project-id (resolve-project-id directory)
                         wrap-data  (rescue {} (json/read-str (:text response) :key-fn keyword))
                         lifecycle  (run-post-wrap-lifecycle project-id agent-id directory wrap-data)]
                     (log/info "wrap-lifecycle: completed" lifecycle)
                     (enrich-wrap-response response lifecycle)))

           ;; Unknown shape — pass through
           :else response))))
   "wrap-lifecycle: wrapped handle-wrap-crystallize for post-crystallization lifecycle"))

;; true when the wrapper was installed, nil when the host var is absent or
;; already wrapped (wrap-var/wrap-var!'s answer)
(m/=> wrap-crystallize-with-lifecycle! [:=> [:cat] [:maybe :boolean]])
