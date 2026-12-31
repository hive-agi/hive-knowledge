;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.friction.core
  "Pure calculations over FrictionReports: identity, tags, content, merging a
   repeat sighting, resolving an open report, and reading a stored entry back
   as a Summary.

   Stratum: Promote. No I/O, no atoms, no logging. The store is the only
   boundary; everything it decides is computed here first.

   Persistence shape: a report is stored as an ordinary memory entry of type
   `tool-friction`. Everything a query or the catchup block filters on lives in
   TAGS (one tag family per field), the human-readable account lives in
   CONTENT. Tags are the contract; content is for people."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-knowledge.friction.schema :as s]
            [malli.error :as me])
  (:import [java.security MessageDigest]))

;; =============================================================================
;; Vocabulary
;; =============================================================================

(def entry-type
  "Memory type every report is stored as."
  "tool-friction")

(def cost-order
  "Worst first. A lower index is a worse cost."
  [:blocked :detour :papercut :none])

(def tool-owners
  "Canonical tool -> the repository that owns its fix. A report is scoped to
   the owner so it lands where the fix happens, not where the agent stood.
   Register a tool by adding an entry."
  {"code"     "hive-carto"
   "memory"   "hive-mcp"
   "multi"    "hive-mcp"
   "project"  "hive-mcp"
   "git"      "hive-git"
   "hot"      "hive-hot"
   "swarm"    "hive-agent"
   "emacs"    "hive-emacs"
   "observe"  "hive-observability"
   "bash"     "basic-tools-mcp"
   "fs"       "basic-tools-mcp"
   "web"      "hive-ingestor-web"
   "clojure_eval" "bb-mcp"})

(def external-owner
  "Owner of a tool no hive repository ships (harness built-ins, foreign MCP
   servers). Accepted and surfaced, never routed to a fix."
  "external")

;; =============================================================================
;; Identity
;; =============================================================================

(defn canonical-tool
  "The tool's name without the hive MCP server prefix, so the same tool
   reached through different clients is one tool. Other servers keep their
   full name: `mcp__hive__memory` -> `memory`, `mcp__pg__query` unchanged."
  [tool]
  (let [t (str/trim (str tool))]
    (if-let [[_ bare] (re-matches #"mcp__hive__(.+)" t)] bare t)))

(defn owner-of
  "The repository that owns TOOL's fix. An explicit OWNER wins."
  ([tool] (owner-of tool nil))
  ([tool owner]
   (or (when-not (str/blank? owner) owner)
       (get tool-owners (canonical-tool tool))
       (if (str/starts-with? (str tool) "mcp__") external-owner "hive-mcp"))))

(defn tool-cmd
  "`tool/command`, or the bare tool when there is no command."
  [tool command]
  (let [t (canonical-tool tool)]
    (if (str/blank? command) t (str t "/" (str/trim command)))))

(defn normalize-observed
  "OBSERVED with run-specific noise removed, for identity only: lower-cased,
   ids and numbers collapsed to `#`, whitespace collapsed, capped at 200
   chars. Two agents hitting the same wall in different runs normalize equal."
  [observed]
  (let [s (-> (str observed)
              str/lower-case
              (str/replace #"[0-9a-f]{8,}(-[0-9a-f]{4,})*" "#")
              (str/replace #"\d+" "#")
              (str/replace #"\s+" " ")
              str/trim)]
    (subs s 0 (min 200 (count s)))))

(defn- sha-hex [^String s]
  (let [d (.digest (MessageDigest/getInstance "SHA-256") (.getBytes s "UTF-8"))]
    (apply str (map #(format "%02x" (bit-and % 0xff)) d))))

(defn fingerprint
  "Stable identity of the friction REPORT describes: tool, command, kind and
   the normalized observation. Who reported it, and what it cost them, is not
   part of the identity: those are sightings of the same friction."
  [{:keys [tool command kind observed]}]
  (subs (sha-hex (str/join "|" [(canonical-tool tool)
                                (str/trim (str command))
                                (name kind)
                                (normalize-observed observed)]))
        0 12))

;; =============================================================================
;; Cost
;; =============================================================================

(defn cost-rank
  "Index of COST in cost-order; unknown costs rank last."
  [cost]
  (let [i (.indexOf ^java.util.List cost-order cost)]
    (if (neg? i) (count cost-order) i)))

(defn worst-cost [a b]
  (if (<= (cost-rank a) (cost-rank b)) a b))

(defn escalate
  "One step worse than COST, saturating at :blocked."
  [cost]
  (nth cost-order (max 0 (dec (min (cost-rank cost) (dec (count cost-order)))))))

;; =============================================================================
;; Tags (the persisted contract)
;; =============================================================================

(def ^:private tag-prefix
  {:tool "tool:" :tool-cmd "tool-cmd:" :kind "friction-kind:"
   :cost "friction-cost:" :status "friction-status:" :origin "friction-source:"
   :fp "friction-fp:" :count "friction-count:" :seen "friction-seen:"
   :scope "scope:project:" :agent "agent:"})

(defn- tag [field v] (str (tag-prefix field) (if (keyword? v) (name v) v)))

(defn- tag-values
  "Every value carried by FIELD's tag family in TAGS."
  [tags field]
  (let [p (tag-prefix field)]
    (into [] (keep #(when (str/starts-with? % p) (subs % (count p)))) tags)))

(defn- tag-value [tags field] (first (tag-values tags field)))

(defn- set-tag
  "TAGS with FIELD's family replaced by the single value V."
  [tags field v]
  (let [p (tag-prefix field)]
    (conj (into [] (remove #(str/starts-with? % p)) tags) (tag field v))))

(def reserved-tag-prefixes
  "Tag families the friction contract owns. A caller tag in one of them is
   dropped, so a label can never forge a status, count, scope or owner."
  ["friction-" "tool:" "tool-cmd:" "scope:" "agent:"])

(defn user-tags
  "The caller labels of REPORT that may be stored: trimmed, non-blank,
   distinct, outside every reserved family and not the entry type."
  [{:keys [tags]}]
  (into []
        (comp (map #(str/trim (str %)))
              (remove str/blank?)
              (remove #{entry-type})
              (remove (fn [t] (some #(str/starts-with? t %) reserved-tag-prefixes)))
              (distinct))
        tags))

(defn report->tags
  "The tags a fresh REPORT is stored under, status :open, one sighting, plus
   its caller labels (`user-tags`)."
  [report]
  (let [{:keys [tool command kind cost origin agent-id owner]} report]
    (cond-> (into [entry-type
                   (tag :tool (canonical-tool tool))
                   (tag :tool-cmd (tool-cmd tool command))
                   (tag :kind kind)
                   (tag :cost cost)
                   (tag :status :open)
                   (tag :origin origin)
                   (tag :fp (fingerprint report))
                   (tag :count 1)
                   (tag :scope (owner-of tool owner))]
                  (user-tags report))
      (not (str/blank? agent-id)) (conj (tag :seen agent-id)
                                        (tag :agent agent-id)))))

(defn render-content
  "The human-readable account of REPORT. Never parsed back."
  [{:keys [tool command kind cost observed expected workaround repro
           agent-id agent-kind model]}]
  (str/join
   "\n"
   (cond-> [(str "tool-friction: " (tool-cmd tool command)
                 " (" (name kind) ", " (name cost) ")")
            ""
            (str "Observed: " observed)]
     expected   (conj (str "Expected: " expected))
     workaround (conj (str "Workaround: " workaround))
     repro      (conj (str "Repro: " repro))
     agent-id   (conj (str "Reported by: " agent-id
                           (when (or agent-kind model)
                             (str " (" (str/join ", " (remove nil? [(some-> agent-kind name) model])) ")")))))))

(defn report->entry
  "The memory entry a fresh REPORT is written as."
  [report]
  {:type entry-type
   :content (render-content report)
   :tags (report->tags report)
   :duration "medium"
   :project-id (owner-of (:tool report) (:owner report))})

(defn sighting-count
  [tags]
  (or (some-> (tag-value tags :count) parse-long) 1))

(def sighting-policy
  "What a new sighting does to a stored friction, by its status tag value.
   :regress reopens and escalates cost (a fix stopped holding), :reopen
   reopens (the friction reproduces after all). A status absent here (open,
   wontfix, duplicate, the legacy intermediates) keeps its status."
  {"fixed"                     :regress
   "resolved/fixed"            :regress
   "resolved/stale"            :reopen
   "resolved/not-reproducible" :reopen})

(defn merge-sighting
  "TAGS of a stored friction after REPORT sighted it again: count + 1, the
   reporting agent added to the seen set, cost raised to the worse of the two.
   What a sighting does to a CLOSED friction is `sighting-policy`: a fixed one
   regressed (it reopens and its cost escalates one step beyond the worse of
   the two), a stale or not-reproducible one evidently reproduces (it reopens),
   and a wontfix or duplicate one stays closed."
  [tags report]
  (let [stored-cost (some-> (tag-value tags :cost) keyword)
        cost        (worst-cost (or stored-cost :none) (:cost report))
        policy      (sighting-policy (tag-value tags :status))
        regressed?  (= :regress policy)
        agent-id    (:agent-id report)]
    (cond-> (-> (vec tags)
                (set-tag :count (inc (sighting-count tags)))
                (set-tag :cost (if regressed? (escalate cost) cost)))
      (#{:regress :reopen} policy) (set-tag :status :open)
      (and (not (str/blank? agent-id))
           (not (some #{(tag :seen agent-id)} tags)))
      (conj (tag :seen agent-id))

      true
      (into (remove (set tags)) (user-tags report)))))

(defn resolve-tags
  "Pure open -> resolved/<resolution> transition. Return invalid errors without
   changing tags when the resolution is unknown, duplicate target absent, or
   the report is no longer open. Optional ref and note remain searchable tags.

   A :fixed resolution must say where the fix lives: REF (the commit or PR)
   and BRANCH (where that commit sits, e.g. staging or main). A fix that only
   exists on a branch the running server does not load is not live, and a
   bare `fixed` hid exactly that; the branch tag lets a reader tell."
  [tags {:keys [resolution duplicate-of ref note branch]}]
  (let [status (tag-value tags :status)
        fixed? (= :fixed resolution)
        errors (cond-> {}
                 (not (m/validate s/Resolution resolution))
                 (assoc :resolution ["must be fixed, wontfix, duplicate, stale or not-reproducible"])
                 (and (= :duplicate resolution) (str/blank? duplicate-of))
                 (assoc :duplicate_of ["required for duplicate resolution"])
                 (and (some? ref) (str/blank? ref))
                 (assoc :ref ["must be non-empty when supplied"])
                 (and fixed? (nil? ref))
                 (assoc :ref ["required for fixed resolution: the fixing commit or PR"])
                 (and (some? branch) (str/blank? branch))
                 (assoc :branch ["must be non-empty when supplied"])
                 (and fixed? (nil? branch))
                 (assoc :branch ["required for fixed resolution: the branch the fix is on, e.g. staging or main"])
                 (and (some? note) (str/blank? note))
                 (assoc :note ["must be non-empty when supplied"])
                 (not= "open" status)
                 (assoc :status ["friction must be open to resolve"]))]
    (if (seq errors)
      {:status :invalid :errors errors}
      {:status :resolved
       :tags (cond-> (set-tag (vec tags) :status (str "resolved/" (name resolution)))
               ref (conj (str "friction-resolution-ref:" ref))
               branch (conj (str "friction-resolution-branch:" branch))
               note (conj (str "friction-resolution-note:" note))
               (= :duplicate resolution) (conj (str "friction-duplicate-of:" duplicate-of)))})))

;; =============================================================================
;; Reading back
;; =============================================================================

(defn entry->summary
  "Summary of a stored friction ENTRY, read from its tags. Entries written by
   hand before this namespace existed read the same way, with one sighting."
  [{:keys [id tags]}]
  (let [tags (mapv str tags)]
    {:id       (str id)
     :tool-cmd (or (tag-value tags :tool-cmd) (tag-value tags :tool) "?")
     :kind     (keyword (or (tag-value tags :kind) "bug"))
     :cost     (keyword (or (tag-value tags :cost) "none"))
     :count    (sighting-count tags)
     :agents   (into #{} (concat (tag-values tags :seen) (tag-values tags :agent)))
     :status   (keyword (or (tag-value tags :status) "open"))}))

(defn rank-summaries
  "SUMMARIES worst first: cost, then distinct agents, then sightings. Praise
   never outranks friction."
  [summaries]
  (sort-by (juxt #(if (= :praise (:kind %)) 1 0)
                 (comp cost-rank :cost)
                 (comp - count :agents)
                 (comp - :count))
           summaries))

(defn summary-line
  "One catchup line for SUMMARY."
  [{:keys [id tool-cmd kind cost count agents]}]
  (str tool-cmd " [" (name kind) "/" (name cost) "] x" count
       " (" (clojure.core/count agents) " agents) " id))

;; =============================================================================
;; Validation
;; =============================================================================

(def ^:private report-explainer (m/explainer s/FrictionReport))

(defn report-errors
  "Nil when REPORT is a valid FrictionReport, else a humanized error map."
  [report]
  (some-> (report-explainer report) me/humanize))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private MaybeCost
  "A cost as read from a stored tag or a report: any keyword (unknown costs
   rank last), or nil."
  [:maybe [:keyword {:gen/elements [:blocked :detour :papercut :none :weird]}]])

(def ^:private TagStrs
  "Stored tags as these fns read them: strings."
  [:sequential {:gen/max 8}
   [:string {:gen/elements ["friction-count:3" "friction-status:fixed" "friction-status:open"
                            "friction-status:resolved/stale" "friction-cost:detour"
                            "friction-seen:a1" "friction-count:x" "tool-friction"]}]])

(def HumanErrors
  "`me/humanize` of a FrictionReport explanation: field -> messages."
  [:map-of :keyword [:sequential :string]])

(def ResolveResult
  "resolve-tags' answer: the new tags, or why the transition is refused."
  [:multi {:dispatch :status}
   [:resolved [:map [:status [:= :resolved]] [:tags [:vector :string]]]]
   [:invalid [:map [:status [:= :invalid]] [:errors [:map-of :keyword [:vector :string]]]]]])

(m/=> canonical-tool [:=> [:cat [:maybe :string]] :string])
(m/=> owner-of [:function
                [:=> [:cat [:maybe :string]] :string]
                [:=> [:cat [:maybe :string] [:maybe :string]] :string]])
(m/=> tool-cmd [:=> [:cat [:maybe :string] [:maybe :string]] :string])
(m/=> normalize-observed [:=> [:cat [:maybe :string]] [:string {:max 200}]])
(m/=> fingerprint [:=> [:cat s/FrictionReport] s/Fingerprint])
(m/=> cost-rank [:=> [:cat MaybeCost] [:int {:min 0 :max 4}]])
(m/=> worst-cost [:=> [:cat MaybeCost MaybeCost] MaybeCost])
(m/=> escalate [:=> [:cat MaybeCost] s/Cost])
(m/=> report->tags [:=> [:cat s/FrictionReport] s/Tags])
(m/=> render-content [:=> [:cat s/FrictionReport] [:string {:min 1}]])
(m/=> report->entry [:=> [:cat s/FrictionReport]
                     [:map [:type [:= entry-type]] [:content :string] [:tags s/Tags]
                      [:duration [:= "medium"]] [:project-id :string]]])
(m/=> sighting-count [:=> [:cat [:maybe TagStrs]] :int])
(m/=> user-tags [:=> [:cat [:map [:tags {:optional true} [:maybe [:sequential :any]]]]] [:vector :string]])
(m/=> merge-sighting [:=> [:cat TagStrs [:map
                                         [:tags {:optional true} [:maybe [:sequential :string]]]
                                         [:cost {:optional true} MaybeCost]
                                         [:agent-id {:optional true} [:maybe :string]]]]
                      [:vector :string]])
(m/=> resolve-tags [:=> [:cat TagStrs s/ResolveOpts] ResolveResult])
(m/=> entry->summary [:=> [:cat s/StoredEntry] s/SummaryRead])
(m/=> rank-summaries [:=> [:cat [:sequential s/SummaryRead]] [:sequential s/SummaryRead]])
(m/=> summary-line [:=> [:cat s/SummaryRead] :string])
(m/=> report-errors [:=> [:cat :map] [:maybe HumanErrors]])
