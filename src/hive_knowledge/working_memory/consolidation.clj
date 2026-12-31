;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.working-memory.consolidation
  "Settle-time consolidation: ONE long-term memory per workspace, folded in
   place, with a derived-from edge to the card.

   The first terminal entry of workspace W adds one memory (type knowledge,
   tags wm-workspace:<W>, run-spine and the card's scope:project tag, explicit
   duration long) and mints the edge memory --derived-from--> W. Every later
   terminal entry folds into THAT memory through update-entry!: the id is
   kept, so its KG edges survive, and the store re-embeds the new content.
   This is the in-place pattern of hive-mcp.crystal.consolidate.

   Each entry lands under its marker `[wm:<entry-id>@<rev>]`. A fold whose
   marker is already in the content changes nothing and answers the same id,
   which is the port's idempotence per [id revision] under at-least-once
   events. A :settled entry becomes a section under `## Settled`; an
   :abandoned entry becomes ONE line under `## Abandoned` (a negative note).

   Embedding happens only here: a put never touches the memory store.

   Deps are ports, so a test hands in a stub memory store and an edge sink:
     :memory-store       (fn []) -> hive-spi IMemoryStore, or nil
     :link!              (fn [from to relation]) -> edge id, or nil/throw
     :resolve-workspace  (fn [ws]) -> {:title :tags ..} or nil
     :now-iso            (fn []) -> ISO instant"
  (:require [clojure.string :as str]
            [hive-dsl.bounded-atom :refer [bounded-atom bput! bget bclear!]]
            [hive-spi.memory.ports :as mem]
            [hive-spi.working-memory.entry :as entry]
            [hive-spi.working-memory.ports :as ports]
            [malli.core :as m]
            [taoensso.timbre :as log]))

(def memory-type "The type of the workspace memory." "knowledge")

(def memory-duration "The explicit duration of the workspace memory." "long")

(def duration-days "Days the explicit duration keeps the memory." 90)

(def abandoned-line-chars "An abandoned reason is clipped to this in its one line." 300)

(def settled-heading "## Settled")

(def abandoned-heading "## Abandoned")

(defn workspace-tag
  "The tag naming the workspace memory of WS."
  [ws]
  (str "wm-workspace:" ws))

(defn marker
  "The idempotence marker of ENTRY: `[wm:<entry-id>@<rev>]`."
  [{:keys [id revision]}]
  (str "[wm:" id "@" revision "]"))

;; =============================================================================
;; Content (pure)
;; =============================================================================

(defn scope-tag
  "The first scope:project:<id> tag of TAGS, or nil."
  [tags]
  (some #(when (and (string? %) (str/starts-with? % "scope:project:")) %) tags))

(defn- one-line [s n]
  (let [s (str/replace (str s) #"\s+" " ")]
    (if (> (count s) n) (str (subs s 0 n) " ...") s)))

(defn initial-content
  "The content of a fresh workspace memory for WS, before any fold."
  [ws title]
  (str "# Workspace " ws (when-not (str/blank? (str title)) (str ": " (one-line title 200))) "\n"
       "Long-term memory of the working-memory workspace " ws
       " (a kanban card or plan). Written by settle-time consolidation; each claim carries its marker wm:<entry-id>@<rev> in brackets.\n\n"
       settled-heading "\n\n"
       abandoned-heading "\n"))

(defn- meta-line [{:keys [owner sha branch supersedes provenance]}]
  (str/join " | " (cond-> [(str "owner: " (:agent owner))]
                    sha (conj (str "sha: " sha))
                    branch (conj (str "branch: " branch))
                    supersedes (conj (str "supersedes: " supersedes))
                    (:run-id provenance) (conj (str "run: " (:run-id provenance))))))

(def settled-claim-chars
  "Characters of a settled claim its section carries; a longer claim is cut
   and points at the entry."
  1500)

(def max-content-chars
  "Size bound of the workspace memory: past it the oldest settled sections
   roll up into one line each (the newest section always stays whole)."
  64000)

(def rollup-claim-chars "Claim characters a rolled-up line keeps." 60)

(defn get-pointer
  "How to read the whole entry KEY of WS."
  [ws k]
  (str "memory workspace get workspace=" ws " key=" k))

(defn settled-section
  "The section a :settled ENTRY folds in as: its claim cut to
   `settled-claim-chars`, with a pointer to the entry when cut."
  [{:keys [key claim workspace-id] :as e}]
  (let [c (str claim)
        body (if (> (count c) settled-claim-chars)
               (str (subs c 0 settled-claim-chars) " ...\n-> full claim: " (get-pointer workspace-id key))
               c)]
    (str "### " key " " (marker e) "\n" (meta-line e) "\n" body "\n")))

(defn abandoned-line
  "The one line an :abandoned ENTRY folds in as."
  [{:keys [key claim owner] :as e}]
  (str "- " key " " (marker e) " (" (:agent owner) "): " (one-line claim abandoned-line-chars) "\n"))

(defn folded?
  "True when CONTENT already carries ENTRY's marker."
  [content e]
  (str/includes? (str content) (marker e)))

(defn- rollup-line
  "The one line an old settled SECTION (its text, `### key [marker]` first)
   rolls up into: key, marker, the claim's head, and the pointer to the entry.
   WS names the workspace."
  [ws section]
  (let [[head _meta & body] (str/split-lines section)
        [_ k mk] (re-find #"^### (\S+) (\[wm:[^\]]+\])" (str head))
        claim (->> body (remove #(str/starts-with? % "-> full claim: ")) (str/join " "))]
    (str "- " k " " mk " (rolled up): " (one-line claim rollup-claim-chars)
         " -> " (get-pointer ws k) "\n")))

(defn roll-up
  "CONTENT with its oldest settled sections rolled up into one line each,
   oldest first, until it fits `max-content-chars` or one full section is
   left. Markers survive, so a refold stays a no-op. WS names the workspace.
   Pure."
  [content ws]
  (loop [c (str content)]
    (let [s (str/index-of c settled-heading)
          a (str/last-index-of c abandoned-heading)
          i (when (and s a) (str/index-of c "\n### " s))
          j (when (and i (< i a)) (str/index-of c "\n### " (inc i)))]
      (if (and (> (count c) max-content-chars) i j (< j a))
        (recur (str (subs c 0 (inc i)) (rollup-line ws (subs c (inc i) (inc j))) (subs c (inc j))))
        c))))

(defn fold-content
  "CONTENT with the terminal ENTRY folded in: a settled section inserted
   before the Abandoned heading, or an abandoned line appended. A content
   without the headings (edited by hand) gets them back. Unchanged when the
   marker is already there. Then bounded by `roll-up`. Pure."
  [content e]
  (let [c (str content)
        c (if (str/includes? c settled-heading) c (str c "\n" settled-heading "\n\n"))
        c (if (str/includes? c abandoned-heading) c (str c "\n" abandoned-heading "\n"))]
    (cond
      (folded? c e) c
      (= :abandoned (:status e))
      (roll-up (str (str/trimr c) "\n" (abandoned-line e)) (:workspace-id e))
      :else
      (let [i (str/last-index-of c abandoned-heading)]
        (roll-up (str (subs c 0 i) (settled-section e) "\n" (subs c i)) (:workspace-id e))))))

(defn expires-at
  "ISO instant `duration-days` after NOW-ISO, or nil."
  [now-iso]
  (try (str (.plus (java.time.Instant/parse (str now-iso))
                   (java.time.Duration/ofDays duration-days)))
       (catch Exception _ nil)))

;; =============================================================================
;; Locating the workspace memory
;; =============================================================================

(defonce ^{:doc "Workspace id -> {:id memory-id :edge? bool}. A read cache only:
                 the memory store stays the source of truth."}
  known
  (bounded-atom {:max-entries 2000 :eviction-policy :lru}))

(defn reset-cache!
  "Forget every cached workspace memory id. For testing."
  []
  (bclear! known))

(defonce ^:private locks (java.util.concurrent.ConcurrentHashMap.))

(defn- lock-for ^Object [ws]
  (.computeIfAbsent ^java.util.concurrent.ConcurrentHashMap locks ws
                    (reify java.util.function.Function (apply [_ _] (Object.)))))

(defn- has-tag? [e tag] (some #(= tag %) (:tags e)))

(defn find-memory
  "The workspace memory entry of WS in STORE, or nil: the cached id when it
   still resolves, else a tag query (exact tag match, oldest first)."
  [store ws]
  (let [tag (workspace-tag ws)
        cached (some->> (bget known ws) :id (mem/get-entry store))]
    (or (when (and (map? cached) (has-tag? cached tag)) cached)
        (->> (mem/query-entries store {:type memory-type :tags [tag] :limit 10})
             (filter #(has-tag? % tag))
             (sort-by (juxt :created :id))
             first))))

;; =============================================================================
;; The consolidator
;; =============================================================================

(defn- refused [error] {:ok? false :error error})

(defn- link-once!
  "Mint memory --derived-from--> WS unless already minted for this memory.
   Answers true when the edge exists (minted now or before)."
  [{:keys [link!]} ws mem-id]
  (let [c (bget known ws)]
    (if (and (= mem-id (:id c)) (:edge? c))
      true
      (let [ok? (try (some? (when link! (link! mem-id ws :derived-from)))
                     (catch Exception e
                       (log/warn e "working-memory: derived-from edge failed" {:from mem-id :to ws})
                       false))]
        (bput! known ws {:id mem-id :edge? ok?})
        ok?))))

(defn- create!
  [{:keys [resolve-workspace now-iso]} store e]
  (let [ws   (:workspace-id e)
        info (try (when resolve-workspace (resolve-workspace ws)) (catch Exception _ nil))
        st   (scope-tag (:tags info))
        now  (if now-iso (now-iso) (str (java.time.Instant/now)))
        exp  (expires-at now)
        res  (mem/add-entry! store
                             (cond-> {:type memory-type
                                      :content (fold-content (initial-content ws (:title info)) e)
                                      :tags (cond-> [(workspace-tag ws) "run-spine"] st (conj st))
                                      :duration memory-duration}
                               st  (assoc :project-id (subs st (count "scope:project:")))
                               exp (assoc :expires exp)))]
    (when (string? res) res)))

(defn consolidate*
  "Fold the terminal ENTRY into its workspace memory through DEPS. Answers a
   ConsolidationReceipt. The receipt's :edges list the derived-from edge tying
   the memory to the workspace whenever that edge exists, whether this fold
   minted it or an earlier one did; it is minted once per memory."
  [deps e]
  (cond
    (not (ports/valid-entry? e)) (refused :wm/invalid-entry)
    (not (entry/terminal? e)) (refused :wm/not-terminal)
    :else
    (let [store ((:memory-store deps))]
      (if (nil? store)
        (refused :wm/store-unavailable)
        (let [ws (:workspace-id e)]
          (locking (lock-for ws)
            (try
              (let [existing (find-memory store ws)
                    mem-id   (if existing
                               (do (when-not (folded? (:content existing) e)
                                     (mem/update-entry! store (:id existing)
                                                        {:content (fold-content (:content existing) e)}))
                                   (:id existing))
                               (create! deps store e))]
                (if-not mem-id
                  (refused :wm/store-unavailable)
                  (let [edge? (link-once! deps ws mem-id)]
                    {:ok? true :long-term-id mem-id
                     :edges (if edge? [{:relation :derived-from :to ws}] [])})))
              (catch Exception ex
                (log/warn ex "working-memory: consolidation failed" {:workspace ws})
                (refused :wm/store-unavailable)))))))))

(defrecord MemoryConsolidator [deps]
  ports/IConsolidation
  (consolidate! [_ e]
    ;; the fold renders content with str/pr-str: never under the caller's
    ;; print bindings (review 20261206153105-76a33f3e, S6)
    (binding [*print-length* nil *print-level* nil]
      (consolidate* deps e))))

(defn consolidator
  "An IConsolidation over DEPS (see the namespace doc)."
  [deps]
  (->MemoryConsolidator deps))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Deps
  [:map
   [:memory-store ifn?]
   [:link! {:optional true} [:maybe ifn?]]
   [:resolve-workspace {:optional true} [:maybe ifn?]]
   [:now-iso {:optional true} [:maybe ifn?]]])

(m/=> workspace-tag [:=> [:cat :string] :string])
(m/=> marker [:=> [:cat :map] :string])
(m/=> scope-tag [:=> [:cat [:maybe [:sequential :any]]] [:maybe :string]])
(m/=> initial-content [:=> [:cat :string :any] :string])
(m/=> settled-section [:=> [:cat :map] :string])
(m/=> abandoned-line [:=> [:cat :map] :string])
(m/=> folded? [:=> [:cat :any :map] :boolean])
(m/=> fold-content [:=> [:cat :any :map] :string])
(m/=> expires-at [:=> [:cat :any] [:maybe :string]])
(m/=> reset-cache! [:=> [:cat] :nil])
(m/=> find-memory [:=> [:cat :any :string] [:maybe :map]])
(m/=> consolidate* [:=> [:cat Deps :any] ports/ConsolidationReceipt])
(m/=> consolidator [:=> [:cat Deps] ports/Consolidator])
