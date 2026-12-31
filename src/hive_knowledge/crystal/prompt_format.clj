(ns hive-knowledge.crystal.prompt-format
  "Pure formatting functions for wrap synthesis prompts.

   Each function transforms one harvested data source into a prompt-ready
   markdown string. All functions are pure (no IO, no state) and independently
   testable.

   SRP: One function per data source. No nested let blocks."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-knowledge.crystal.schema :as s]))

;; =============================================================================
;; Constants
;; =============================================================================

(def ^:const ^:private max-content-preview 200)
(def ^:const ^:private max-kg-edges-in-prompt 30)

;; =============================================================================
;; Generic Helpers
;; =============================================================================

(defn truncate
  "Truncate string to max-len chars."
  [s max-len]
  (let [s (str s)]
    (subs s 0 (min max-len (count s)))))

(defn format-list-or-empty
  "Format items as markdown list, or return fallback if empty.
   item-fn transforms each item into a string."
  [items item-fn fallback]
  (if (seq items)
    (->> items (map item-fn) (str/join "\n"))
    fallback))

;; =============================================================================
;; Progress Notes
;; =============================================================================

(defn format-progress-notes
  "Format progress notes as markdown list items (max 200 chars each)."
  [progress-notes]
  (format-list-or-empty
   (->> (or progress-notes []) (filter map?) (keep :content))
   #(str "- " (truncate % max-content-preview))
   "(no progress notes)"))

;; =============================================================================
;; Completed Tasks
;; =============================================================================

(defn format-completed-tasks
  "Format completed tasks as markdown list items."
  [completed-tasks]
  (format-list-or-empty
   (->> (or completed-tasks []) (filter map?) (keep :content))
   #(str "- " (truncate % max-content-preview))
   "(no completed tasks)"))

;; =============================================================================
;; Git Commits
;; =============================================================================

(defn format-git-commits
  "Format git commit one-liners as markdown list."
  [git-commits]
  (format-list-or-empty
   git-commits
   #(str "- " %)
   "(no commits)"))

;; =============================================================================
;; Hivemind Shouts (with scoping)
;; =============================================================================

(defn scope-shouts
  "Filter hivemind shouts to project scope and coordination tree.
   Returns filtered vec of shout maps."
  [hivemind-messages target-project-id coordination-agent-ids]
  (let [shouts (or hivemind-messages [])
        coord-set (when (seq coordination-agent-ids)
                    (set coordination-agent-ids))]
    (if (or target-project-id coord-set)
      (->> shouts
           (filter (fn [s]
                     (let [s-project (or (:project-id s) (:p s))
                           s-agent (or (:agent-id s) (:a s))]
                       (and (or (nil? target-project-id)
                                (nil? s-project)
                                (= s-project target-project-id))
                            (or (nil? coord-set)
                                (nil? s-agent)
                                (contains? coord-set s-agent))))))
           vec)
      shouts)))

(defn shout-empty?
  "True when a shout carries no identifying fields nor message/task body.
   Empty shouts otherwise render as bare `- [] () ` lines that pollute the
   LLM synthesis prompt without adding any signal.

   Bug 20260428091106-06a2089d (2026-04-27): high-throughput bulk kanban
   close emitted 11 shouts that the LLM saw rendered as `[] ()` because
   the formatter destructured the wrong key set (see `format-shout`)."
  [shout]
  (let [agent (or (:agent-id shout) (:a shout))
        etype (or (:event-type shout) (:e shout))
        msg   (or (:message shout) (:m shout))
        task  (or (:task shout) (:t shout))]
    (every? (fn [v] (or (nil? v)
                        (and (string? v) (str/blank? v))))
            [agent etype msg task])))

(defn format-shout
  "Format a single hivemind shout as a markdown list item.

   Accepts BOTH the full shape produced by `hivemind/shout!`
   (`:agent-id`/`:event-type`/`:message`/`:task`) and the abbreviated
   shape returned by `piggyback/fetch-history` (`:a`/`:e`/`:m`/`:t`).

   Bug 20260428091106-06a2089d: missing the abbreviated-key fallback
   caused every shout harvested via `fetch-history` to render as
   `- [] () ` because the destructure missed all three abbreviated keys.
   The empty-shout LLM prompt pollution was diagnosed via the `[] ()`
   signature in synthesis output during high-throughput batch ops."
  [shout]
  (let [agent (or (:agent-id shout) (:a shout))
        etype (or (:event-type shout) (:e shout))
        msg   (or (:message shout) (:m shout))
        task  (or (:task shout) (:t shout))
        body  (or (when-not (str/blank? (str msg)) msg)
                  (when-not (str/blank? (str task)) task)
                  "")]
    (str "- [" (or agent "?") "] ("
         (cond
           (keyword? etype) (name etype)
           (nil? etype)     "?"
           :else            etype)
         ") " body)))

(defn format-shouts
  "Format hivemind shouts as markdown list. Drops empty shouts so the LLM
   prompt is not polluted with bare `- [] () ` lines (see `format-shout`)."
  [shouts]
  (let [non-empty (remove shout-empty? (or shouts []))]
    (format-list-or-empty non-empty format-shout "(no hivemind activity)")))

;; =============================================================================
;; KG Edges
;; =============================================================================

(defn format-kg-relation-summary
  "Format relation type counts as summary string.
   Example: '(12 edges: 5 refines, 3 implements, 4 depends-on)'"
  [edge-count by-relation]
  (str "(" edge-count " edges: "
       (->> by-relation
            (map (fn [[r n]] (str n " " (name r))))
            (str/join ", "))
       ")"))

(defn format-kg-edge
  "Format a single KG edge as a markdown list item."
  [{:kg-edge/keys [from relation to confidence]}]
  (str "- [" from "] --" relation "--> [" to "]"
       (when confidence
         (str " (conf: " (format "%.1f" (double confidence)) ")"))))

(defn format-kg-edges
  "Format KG edges created this session as prompt section.
   Limits to max-kg-edges-in-prompt edges."
  [kg-edges-created]
  (let [edges (or (:edges kg-edges-created) [])
        by-relation (or (:by-relation kg-edges-created) {})]
    (if (seq edges)
      (let [summary (format-kg-relation-summary (count edges) by-relation)
            lines (format-list-or-empty
                   (take max-kg-edges-in-prompt edges)
                   format-kg-edge
                   "")]
        (str summary "\n" lines))
      "(no KG connections made)")))

;; =============================================================================
;; Kanban Movements
;; =============================================================================

(defn format-kanban-movement
  "Format a single kanban status transition as a markdown list item."
  [{:kanban-movement/keys [title from to at]}]
  (str "- \"" (or title "?") "\" "
       (or from "nil") "→" to
       (when at (str " (" at ")"))))

(defn format-kanban-movements
  "Format kanban movements as prompt section."
  [kanban-movements]
  (let [movements (or (:movements kanban-movements) [])]
    (format-list-or-empty movements format-kanban-movement "(no kanban activity)")))

;; =============================================================================
;; Stats Header
;; =============================================================================

(defn format-stats-header
  "Format the session stats header block."
  [{:keys [duration created-count accessed-count recall-count
           shout-count kg-edge-count kanban-mvs-count]}]
  (str "**Duration**: " duration " minutes\n"
       "**Memories created**: " created-count "\n"
       "**Memories accessed**: " accessed-count "\n"
       "**Recall events**: " recall-count "\n"
       "**Hivemind shouts**: " shout-count "\n"
       "**KG edges created**: " kg-edge-count "\n"
       "**Kanban movements**: " kanban-mvs-count))

;; =============================================================================
;; Full Prompt Assembly
;; =============================================================================

(defn assemble-wrap-prompt
  "Assemble the final wrap prompt from system prompt + formatted sections.
   Pure string concatenation — all formatting done upstream."
  [system-prompt stats-header sections]
  (str system-prompt
       "\n\n---\n\n## Session Data\n\n"
       stats-header "\n\n"
       (->> sections
            (map (fn [[heading text]] (str "### " heading "\n" text)))
            (str/join "\n\n"))))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> truncate [:=> [:cat :any [:int {:min 0}]] :string])

(m/=> format-list-or-empty [:=> [:cat [:maybe [:sequential :any]] ifn? :string] :string])

(m/=> format-progress-notes [:=> [:cat [:maybe [:sequential :any]]] :string])

(m/=> format-completed-tasks [:=> [:cat [:maybe [:sequential :any]]] :string])

(m/=> format-git-commits [:=> [:cat [:maybe [:sequential :any]]] :string])

(m/=> scope-shouts
      [:=> [:cat s/Shouts [:maybe :string] [:maybe [:sequential :string]]]
       [:sequential s/Shout]])

(m/=> shout-empty? [:=> [:cat s/Shout] :boolean])

(m/=> format-shout [:=> [:cat s/Shout] :string])

(m/=> format-shouts [:=> [:cat s/Shouts] :string])

(m/=> format-kg-relation-summary
      [:=> [:cat :any [:maybe [:map-of [:or :keyword :string :symbol] :any]]] :string])

(m/=> format-kg-edge [:=> [:cat s/KgEdge] :string])

(m/=> format-kg-edges [:=> [:cat [:maybe s/KgEdgesCreated]] :string])

(m/=> format-kanban-movement [:=> [:cat s/KanbanMovement] :string])

(m/=> format-kanban-movements [:=> [:cat [:maybe s/KanbanMovements]] :string])

(m/=> format-stats-header [:=> [:cat s/StatsHeaderInput] :string])

(m/=> assemble-wrap-prompt
      [:=> [:cat :string :string [:maybe [:sequential [:tuple :string :string]]]] :string])
