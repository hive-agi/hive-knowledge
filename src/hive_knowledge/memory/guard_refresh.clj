;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.memory.guard-refresh
  "Write-side use case: a guard-rule written to memory arms at once.

   The guard reads its rules off memory entries, but only when it refreshes.
   Without this, a rule written to memory stayed inert until someone ran
   `hive-knowledge.guard.addon/refresh!` by hand, or until the seam's periodic
   refresh came due. So a SUCCESSFUL write that names a guard-rule entry
   triggers one refresh through an injected port. A failed write never does.

   Stratification:
     pure     — `add-names-rule?`, `batch-add-names-rule?`, `edit-names-rule?`
                decide from params (and, for an edit, the entry as it was);
                `write-succeeded?` reads core's answer. The rule test itself is
                `hive-knowledge.guard.memory-source/guard-rule-entry?`.
     use case — `rule-write?` reads the prior entry through `:get-entry` only
                for an edit that touches the rule shape; `refreshing` wraps a
                write handler. Effects arrive only through `ports`:
                  :deps-fn                (fn [] {:get-entry (fn [id] Result<entry-or-nil>)})
                  :parse                  (fn [json-text] map-or-nil)
                  :on-guard-rule-written! (fn [] any)
     boundary — hive-knowledge.memory.tools wires these into its handlers, the
                port defaulting to the guard addon's `refresh!`.

   The decision is taken on the params BEFORE the write runs: sealing hides a
   rule block afterwards, and an edit that REMOVES a rule must be judged
   against the entry as it was."
  (:require [hive-dsl.result :as r]
            [hive-knowledge.guard.memory-source :as ms]
            [hive-knowledge.memory.guard-pin :as gpin]
            [taoensso.timbre :as log]
            [malli.core :as m]))

;; =============================================================================
;; Pure
;; =============================================================================

(defn- operations
  "The map operations of batch params."
  [params]
  (let [ops (:operations params)]
    (if (sequential? ops) (filter map? ops) [])))

(defn add-names-rule?
  "True when add params write a guard-rule entry. Pure."
  [params]
  (ms/guard-rule-entry? params))

(m/=> add-names-rule? [:=> [:cat :map] :boolean])

(defn batch-add-names-rule?
  "True when any operation of batch-add params writes a guard-rule entry. Pure."
  [params]
  (boolean (some ms/guard-rule-entry? (operations params))))

(m/=> batch-add-names-rule? [:=> [:cat :map] :boolean])

(defn edit-names-rule?
  "True when an edit of `prior` (the entry as it was, or nil) by `params` can
   change the rule set: it touches the rule shape AND the entry was a rule or
   becomes one. Removing the tag or the block from a rule counts. Pure."
  [prior params]
  (boolean
   (and (gpin/edit-touches-rule-shape? params)
        (or (ms/guard-rule-entry? (gpin/edit-view prior params))
            (ms/guard-rule-entry? prior)))))

(m/=> edit-names-rule? [:=> [:cat [:maybe :map] :map] :boolean])

(defn write-succeeded?
  "True when core's write answer `core-result`, whose text parsed to `parsed`,
   reports success: not flagged an error, and its JSON is a map without an
   `:error`. Anything unreadable is NOT a success. Pure."
  [core-result parsed]
  (boolean
   (and (map? core-result)
        (not (:isError core-result))
        (map? parsed)
        (not (contains? parsed :error)))))

(defn write-event-names-rule?
  "True when a host write event `write` ({:op :added|:updated|:deleted :tags
   :fields ...}, as hive-mcp.events.write-events hands its listeners) can
   have changed the rule set: an add or update whose entry, as written,
   carries the guard-rule tag, or an update that rewrote the tags (removing
   the tag from a rule disarms it). Pure."
  [write]
  (boolean
   (and (map? write)
        (contains? #{:added :updated} (:op write))
        (or (ms/guard-rule-entry? {:tags (:tags write)})
            (and (= :updated (:op write))
                 (some #{:tags "tags"} (:fields write)))))))

(m/=> write-event-names-rule? [:=> [:cat :any] :boolean])

(m/=> write-succeeded? [:=> [:cat :any :any] :boolean])

;; =============================================================================
;; Use case
;; =============================================================================

(defn- edit-rule-write?
  "Result<bool> for one edit's params, reading the prior entry only when the
   edit touches the rule shape."
  [{:keys [get-entry]} {:keys [id] :as params}]
  (if-not (gpin/edit-touches-rule-shape? params)
    (r/ok false)
    (r/let-ok [prior (if (and get-entry id) (get-entry id) (r/ok nil))]
      (r/ok (edit-names-rule? prior params)))))

(defn rule-write?
  "Result<bool>: does the write `command` with `params` name a guard-rule
   entry? Commands other than add/edit/batch-add/batch-edit answer false."
  [deps command params]
  (case command
    "add"        (r/ok (add-names-rule? params))
    "batch-add"  (r/ok (batch-add-names-rule? params))
    "edit"       (edit-rule-write? deps params)
    "batch-edit" (reduce (fn [acc op]
                           (r/let-ok [hit (edit-rule-write? deps op)]
                             (if hit (reduced (r/ok true)) acc)))
                         (r/ok false)
                         (operations params))
    (r/ok false)))

(defn refreshing
  "Wrap the write `handler` for `command` so a SUCCESSFUL write naming a
   guard-rule entry calls `(on-guard-rule-written!)` once, after the write.

   Total over the hook: a failed decision (the prior entry unreadable) or a
   throwing port is logged and skipped, and the handler's answer is returned
   untouched either way. The seam's periodic refresh is the backstop."
  [{:keys [deps-fn parse on-guard-rule-written!]} command handler]
  (fn [params]
    (let [rule? (try (rule-write? (deps-fn) command params)
                     (catch Exception e
                       (r/err :guard/refresh-decision-failed {:message (ex-message e)})))
          out   (handler params)]
      (when (and (r/ok? rule?) (:ok rule?)
                 (write-succeeded? out (parse (:text out))))
        (try
          (on-guard-rule-written!)
          (catch Exception e
            (log/warn e "guard: refresh after a guard-rule write failed" {:command command}))))
      (when (r/err? rule?)
        (log/warn "guard: could not tell whether a write named a guard rule; not refreshed"
                  {:command command :error rule?}))
      out)))

(defn write-listener
  "A host write-event listener (fn [write]) that calls
   `(on-guard-rule-written!)` for every write event naming a guard-rule entry
   (`write-event-names-rule?`), through `run!` (fn [thunk]); the boundary
   passes one that runs it off the writer's thread.

   This is the path every edit takes, whichever surface carried it: the
   `refreshing` wrapper only sees writes that reach this addon's memory
   supertool, and an edit routed straight to core's handler never did. Total: a throwing port is logged."
  [{:keys [on-guard-rule-written! run!] :or {run! (fn [f] (f))}}]
  (fn [write]
    (when (write-event-names-rule? write)
      (run! (fn []
              (try
                (on-guard-rule-written!)
                (catch Exception e
                  (log/warn e "guard: refresh after a guard-rule write event failed"
                            {:op (:op write) :id (:id write)}))))))
    nil))
