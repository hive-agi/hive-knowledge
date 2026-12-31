;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.memory.guard-pin
  "Write-side use case: a guard-rule entry cannot be written with an expiry.

   A guard rule lives in the memory entry that states it. If that entry
   expires, the rule silently stops firing — a disarm nobody sees. So every
   memory write that lands a guard-rule entry (tagged `guard-rule`, or whose
   content carries a ```guard-rule block) has its duration FORCED to
   permanent. Forcing, not refusing: nothing is lost and no author retries.

   Stratification:
     pure    — `hive-knowledge.guard.memory-source/pin-duration` decides;
               `take-pins` splits the report marker off the params.
     use case — `pin-add`, `pin-edit`, `pinned` compose that decision in
               FRONT of a seal prepare fn (before sealing, so a block is still
               readable). Effects arrive only through `deps`:
                 :get-entry (fn [id] Result<entry-or-nil>)
     boundary — hive-knowledge.memory.tools wires these into its handlers.

   The pin runs BEFORE sealing: once content is an envelope the block can no
   longer be seen, and the tag alone would have to carry the decision."
  (:require [hive-dsl.result :as r]
            [hive-knowledge.guard.memory-source :as ms]
            [hive-knowledge.host.cloak :as seal]
            [malli.core :as m]))

(def ^:private pin-key :guard/duration-pinned)

;; =============================================================================
;; Pure
;; =============================================================================

(def ^:private edit-touches
  "Edit params that can turn an entry into, or keep it as, a guard-rule entry
   with a wrong duration."
  [:duration :tags :content :find :replace])

(defn edit-touches-rule-shape?
  "True when an edit changes anything that decides the pin."
  [params]
  (boolean (some #(contains? params %) edit-touches)))

(m/=> edit-touches-rule-shape? [:=> [:cat :map] :boolean])

(defn edit-view
  "The entry as it will look after `params` are applied to `entry`, for the
   rule decision: params' tags/content win where given. An edit that only
   find+replaces keeps the existing content in view (the block, if any, is
   still there), and the replacement text too, so a replace that INTRODUCES
   a block is caught. Pure."
  [entry params]
  {:tags    (if (contains? params :tags) (:tags params) (:tags entry))
   :content (cond
              (contains? params :content) (:content params)
              (contains? params :replace) (str (:content entry) "\n" (:replace params))
              :else                       (:content entry))})

(m/=> edit-view [:=> [:cat [:maybe :map] :map] :map])

(defn take-pins
  "Params -> [params-without-markers pins]. Pins are the
   `{:requested d}` markers `pin-duration` left, each tagged with its
   operation `:index` for batch params. Pure."
  [params]
  (let [top  (get params pin-key)
        ops  (:operations params)
        opsv (when (sequential? ops) (vec ops))
        op-pins (keep-indexed (fn [i op]
                                (when-let [p (and (map? op) (get op pin-key))]
                                  (assoc p :index i)))
                              opsv)]
    [(cond-> (dissoc params pin-key)
       opsv (assoc :operations (mapv #(if (map? %) (dissoc % pin-key) %) opsv)))
     (vec (concat (when top [top]) op-pins))]))

(m/=> take-pins [:=> [:cat :map] [:tuple :map [:vector :map]]])

;; =============================================================================
;; Use case — composed in front of a seal prepare fn
;; =============================================================================

(defn pin-add
  "add params -> Result<params with the duration pinned when it is a rule>."
  [_deps params]
  (r/ok (ms/pin-duration params)))

(defn pin-edit
  "edit params -> Result<params with the duration pinned when the edited
   entry is (or becomes) a guard-rule entry>. Reads the entry through
   `:get-entry` only when the edit touches its rule shape. A missing entry
   pins on the params alone and leaves the not-found to the next stage."
  [{:keys [get-entry]} {:keys [id] :as params}]
  (if-not (edit-touches-rule-shape? params)
    (r/ok params)
    (r/let-ok [entry (if (and get-entry id) (get-entry id) (r/ok nil))]
      (r/ok (ms/pin-duration params (edit-view entry params))))))

(defn pinned
  "Compose `pin` in front of `prepare`: (fn [deps params] Result<params>)."
  [pin prepare]
  (fn [deps params]
    (r/let-ok [params (pin deps params)]
      (prepare deps params))))

(def prepare-add
  "Seal's add prepare with the guard-rule duration pin in front."
  (pinned pin-add seal/prepare-add))

(def prepare-edit
  "Seal's edit prepare with the guard-rule duration pin in front."
  (pinned pin-edit seal/prepare-edit))

(defn prepare-batch-add
  "batch-add params -> Result<params>, each operation pinned then sealed."
  [deps params]
  (seal/prepare-batch deps prepare-add params))

(defn prepare-batch-edit
  "batch-edit params -> Result<params>, each operation pinned then sealed."
  [deps params]
  (seal/prepare-batch deps prepare-edit params))
