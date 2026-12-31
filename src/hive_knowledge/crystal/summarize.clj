(ns hive-knowledge.crystal.summarize
  (:require [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [hive-knowledge.crystal.session :as session]
            [hive-knowledge.crystal.util :as util]
            [taoensso.timbre :as log]
            [malli.core :as m]
            [hive-knowledge.crystal.lifecycle-schema :as ls]))

(declare task-to-progress-note extract-content-summary mechanical-session-summary
         enrich-harvested-context normalize-notes normalize-commits extract-shouts
         meaningful-content? build-synthesis-input try-llm-synthesis
         summarize-session-progress mechanical-memory-summary summarize-memory-activity)

(defn task-to-progress-note
  "Convert a completed kanban task to a progress note.

   Registry key: :cc/task-to-note"
  [{:keys [title context priority started] :as task}]
  (let [completed-at (or (:completed-at task)
                         (.toString (java.time.Instant/now)))
        duration-str (when started
                       (str " (started: " started ")"))
        content (str "## Completed: " title "\n\n"
                     (when context (str context "\n\n"))
                     "Priority: " (or priority "medium")
                     duration-str
                     "\nCompleted: " completed-at)]
    {:type :note
     :content content
     :tags [(session/session-tag) "session-progress" "completed-task"
            (str "priority-" (or priority "medium"))]
     :duration :ephemeral}))

(defn extract-content-summary
  "Extract a one-line summary from note content."
  [content]
  (cond
    (nil? content) "(no content)"
    (string? content) (or (first (str/split-lines content)) "(empty)")
    (map? content) (or (:title content)
                       (:task-type content)
                       (str (keys content)))
    :else (str content)))

(defn- present-text?
  "True when `v` is a non-nil value that is not a blank string."
  [v]
  (and (some? v)
       (if (string? v) (not (str/blank? v)) true)))

(defn summarizable-notes
  "Pure: the map-shaped notes that carry something to summarize — a non-blank
   :content OR a non-blank :title.

   A DataScript-harvested completed task has :title and no :content. Filtering
   on :content alone dropped every such task, so a tasks-only harvest produced
   a nil summary (an earlier bug report, test
   golden-synthesize-tasks-only-not-empty in hive-mcp). hive-mcp's own inline
   fallback was fixed for this in 4de0972d; this registered :cc/summarize-progress
   path overrides it and kept the content-only filter."
  [notes]
  (->> (or notes [])
       (filter map?)
       (filterv #(or (present-text? (:content %))
                     (present-text? (:title %))))))

(defn note-summary-lines
  "Pure: one `- <summary>` line per summarizable note. A note without usable
   :content (nil or a blank string) is summarized from the note map itself,
   which `extract-content-summary` reads as its :title."
  [notes]
  (->> (summarizable-notes notes)
       (map #(extract-content-summary (if (present-text? (:content %)) (:content %) %)))
       (remove #(contains? #{"(no content)" "(empty)"} %))
       (mapv #(str "- " %))))

(defn mechanical-session-summary
  "Mechanical fallback: concatenate notes + commits into a summary template."
  [notes git-commits]
  (let [git-commits (or git-commits [])
        notes-with-content (summarizable-notes notes)
        task-count (count (filter #(some #{"completed-task"} (:tags %)) notes-with-content))
        session-str (session/session-id)
        note-summaries (str/join "\n" (note-summary-lines notes))
        commit-summaries (->> git-commits
                              (map #(str "- " %))
                              (str/join "\n"))
        has-content? (or (seq notes-with-content) (seq git-commits))]
    (when has-content?
      {:type :note
       :content (str "## Session Summary: " session-str "\n\n"
                     "### Completed Tasks: " task-count "\n"
                     note-summaries
                     "\n\n### Commits: " (count git-commits) "\n"
                     commit-summaries)
       :tags [(session/session-tag) "session-summary" "wrap-generated"]
       :duration :short})))

(defn enrich-harvested-context
  "Enrich a thin harvested map by pulling context from hive-mcp public APIs.
   Returns the enriched map (original keys preserved, missing keys filled in)."
  [base-data]
  (let [recalls (rescue nil
                  (when-let [get-recalls (util/try-resolve-sym 'hive-mcp.crystal.recall/get-buffered-recalls)]
                    (get-recalls)))
        created-ids (rescue nil
                      (when-let [get-fn (util/try-resolve-sym 'hive-mcp.crystal.recall/get-created-ids)]
                        (get-fn)))
        session-timing (rescue nil
                         (let [get-start (util/try-resolve-sym 'hive-mcp.crystal.core/get-session-start)
                               timing-fn (util/try-resolve-sym 'hive-mcp.crystal.core/session-timing-metadata)
                               agent-id  (rescue nil
                                           (when-let [ctx-fn (util/try-resolve-sym 'hive-mcp.agent.context/current-agent-id)]
                                             (ctx-fn)))]
                           (when (and get-start timing-fn)
                             (timing-fn (get-start agent-id) (java.time.Instant/now)))))]
    (cond-> base-data
      (and recalls (seq recalls))
      (assoc :recalls recalls
             :memory-ids-accessed (vec (keys recalls)))

      (and created-ids (seq created-ids))
      (assoc :memory-ids-created created-ids)

      session-timing
      (assoc :session-timing session-timing))))

(defn normalize-notes
  "Extract and filter valid notes from raw input."
  [notes]
  (->> (or notes []) (filter map?) vec))

(defn normalize-commits
  "Ensure commits is a vector of strings."
  [git-commits]
  (vec (or git-commits [])))

(defn extract-shouts
  "Extract hivemind messages from harvested map or raw sequence.
   Handles the FOSS/addon arg protocol: 3rd arg to summarize-session-progress
   is the full harvested map, not a bare message list."
  [harvested-or-messages]
  (cond
    (nil? harvested-or-messages) []
    (and (map? harvested-or-messages)
         (contains? harvested-or-messages :hivemind-messages))
    (vec (or (:hivemind-messages harvested-or-messages) []))
    (sequential? harvested-or-messages) (vec harvested-or-messages)
    :else []))

(defn meaningful-content?
  "Does this session have content worth synthesizing?"
  [notes commits shouts]
  (or (seq notes) (seq commits) (seq shouts)))

(defn build-synthesis-input
  "Assemble full synthesis input from harvested map + normalized vectors.
   Preserves all harvested keys (kg-edges, kanban-movements, project-id)
   while overriding the normalized fields."
  [harvested notes commits shouts]
  (merge (when (map? harvested) harvested)
         {:progress-notes    notes
          :completed-tasks   (vec (or (:completed-tasks harvested) []))
          :git-commits       commits
          :hivemind-messages shouts}))

(defn try-llm-synthesis
  "Attempt LLM-powered synthesis with self-enriched context.
   Returns summary map or nil."
  [synthesis-input]
  (let [result (rescue nil
                 (when-let [synthesize-fn (util/try-resolve-sym 'hive-knowledge.crystal.synthesis/synthesize-wrap)]
                   (let [enriched (enrich-harvested-context synthesis-input)]
                     (log/info "try-llm-synthesis: enriched context —"
                               "recalls:" (count (or (:recalls enriched) {}))
                               "created:" (count (or (:memory-ids-created enriched) []))
                               "accessed:" (count (or (:memory-ids-accessed enriched) []))
                               "shouts:" (count (or (:hivemind-messages enriched) []))
                               "timing:" (some? (:session-timing enriched)))
                     (synthesize-fn enriched (session/session-id) session/session-tag))))]
    (when-let [err (:hive-dsl.result/error (meta result))]
      (log/warn "LLM synthesis failed, falling back to mechanical:" (:message err)))
    result))

(defn summarize-session-progress
  "Summarize progress notes into a session summary.
   Attempts LLM synthesis first, falls back to mechanical concatenation.

   3rd arg is the full harvested map from crystal/synthesis (not bare messages).
   Hivemind shouts, KG edges, and kanban movements all flow through to the LLM.

   Registry key: :cc/summarize-progress"
  ([notes git-commits] (summarize-session-progress notes git-commits nil))
  ([notes git-commits harvested]
   (let [notes-vec   (normalize-notes notes)
         commits-vec (normalize-commits git-commits)
         shouts-vec  (extract-shouts harvested)]
     (or (when (meaningful-content? notes-vec commits-vec shouts-vec)
           (try-llm-synthesis (build-synthesis-input harvested notes-vec commits-vec shouts-vec)))
         (mechanical-session-summary notes git-commits)))))

(defn mechanical-memory-summary
  "Mechanical fallback for memory activity summary."
  [{:keys [created accessed]}]
  (when (pos? (+ (or created 0) (or accessed 0)))
    {:type :note
     :content (str "## Session Summary: " (session/session-id) "\n\n"
                   "### Memory Activity\n"
                   "- Memories created: " (or created 0) "\n"
                   "- Memories accessed: " (or accessed 0) "\n")
     :tags [(session/session-tag) "session-summary" "wrap-generated" "coordinator"]
     :duration :short}))

(defn summarize-memory-activity
  "Produce a session summary from memory activity alone.
   Attempts LLM synthesis when meaningful activity exists,
   falls back to mechanical concatenation.

   Accepts optional harvested map (2nd arg from FOSS delegate).
   Hivemind shouts trigger LLM synthesis — richest session signal.

   Registry key: :cc/summarize-memory"
  ([activity] (summarize-memory-activity activity nil))
  ([{:keys [created accessed] :as activity} harvested]
   (let [total      (+ (or created 0) (or accessed 0))
         shouts-vec (extract-shouts (or harvested activity))]
     (when (or (pos? total) (seq shouts-vec))
       (or (when (or (> total 3) (seq shouts-vec))
             (try-llm-synthesis (build-synthesis-input harvested [] [] shouts-vec)))
           (mechanical-memory-summary activity))))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private ContentIn
  "What `extract-content-summary` reads: nil, a string, a note-ish map (its
   :title, else :task-type, else its keys) or any other scalar (str-ed)."
  [:maybe [:or :string
           [:map
            [:title {:optional true} [:maybe :string]]
            [:task-type {:optional true} [:maybe :string]]]
           number? :keyword]])

(m/=> task-to-progress-note [:=> [:cat ls/CompletedTask] ls/MemoryNote])

(m/=> extract-content-summary [:=> [:cat ContentIn] :string])

(m/=> summarizable-notes [:=> [:cat ls/Notes] [:vector :map]])

(m/=> note-summary-lines [:=> [:cat ls/Notes] [:vector :string]])

(m/=> mechanical-session-summary
      [:=> [:cat ls/Notes ls/AnyColl] [:maybe ls/MemoryNote]])

(m/=> enrich-harvested-context [:=> [:cat [:maybe :map]] [:maybe :map]])

(m/=> normalize-notes [:=> [:cat ls/AnyColl] [:vector :map]])

(m/=> normalize-commits [:=> [:cat ls/AnyColl] [:vector :any]])

(m/=> extract-shouts [:=> [:cat ls/Harvested] [:vector :any]])

(m/=> meaningful-content?
      [:=> [:cat ls/AnyColl ls/AnyColl ls/AnyColl] [:maybe [:sequential :any]]])

(m/=> build-synthesis-input
      [:=> [:cat ls/Harvested [:vector :map] [:vector :any] [:vector :any]]
       ls/SynthesisInput])

(m/=> try-llm-synthesis [:=> [:cat ls/WrapHarvest] [:maybe ls/WrapNote]])

(m/=> summarize-session-progress
      [:function
       [:=> [:cat ls/Notes ls/AnyColl] [:maybe ls/WrapNote]]
       [:=> [:cat ls/Notes ls/AnyColl ls/Harvested] [:maybe ls/WrapNote]]])

(m/=> mechanical-memory-summary [:=> [:cat ls/MemoryActivity] [:maybe ls/MemoryNote]])

(m/=> summarize-memory-activity
      [:function
       [:=> [:cat ls/MemoryActivity] [:maybe ls/WrapNote]]
       [:=> [:cat ls/MemoryActivity ls/Harvested] [:maybe ls/WrapNote]]])
