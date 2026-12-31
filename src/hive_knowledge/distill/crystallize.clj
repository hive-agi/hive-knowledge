;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.distill.crystallize
  "Pure core of the distill stage (plan KG-LIFECYCLE, decision D3): turn a
   synthetic cluster and its member entries into a prompt, read the model's
   answer strictly, shape the memory entry to write, pick the synthetics a
   sweep may ask about, and do the cap arithmetic with the clock passed in.

   No LLM call, no memory write, no KG read happens here.

   The answer contract is ONE EDN map and nothing else:
     {:action :create :type :principle|:learning :title \"..\" :content \"..\"}
     {:action :refuse :reason \"..\"}
   Anything else is a refusal with :cause :malformed and the reason why."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [hive-knowledge.distill.schema :as ds]
            [malli.core :as m])
  (:import [java.io PushbackReader StringReader]))

;; =============================================================================
;; Views
;; =============================================================================

(def max-member-chars
  "Characters of one member's content the prompt carries."
  600)

(defn- as-string
  [x]
  (cond (nil? x) nil
        (keyword? x) (name x)
        :else (str x)))

(defn synthetic->view
  "The distill view of a :kg-synthetic/* entity (or of a map already in view
   shape). Members are sorted so the prompt is deterministic."
  [synth]
  (let [k (fn [attr] (or (get synth (keyword "kg-synthetic" (name attr)))
                         (get synth attr)))
        type (k :type)]
    {:id             (str (k :id))
     :type           (when type (keyword type))
     :label          (as-string (k :label))
     :scope          (as-string (k :scope))
     :members        (vec (sort (map str (k :members))))
     :confidence     (let [c (k :confidence)] (when (number? c) c))
     :distill-status (some-> (k :distill-status) keyword)}))

(m/=> synthetic->view [:=> [:cat :map] ds/SyntheticView])

(defn entry->member
  "The prompt's view of a member memory entry: id, type, tags and at most
   `max-member-chars` of content (non-string content is printed)."
  [entry]
  (let [content (:content entry)
        text    (cond (nil? content) ""
                      (string? content) content
                      :else (pr-str content))
        text    (str/trim text)]
    {:id   (str (:id entry))
     :type (as-string (:type entry))
     :tags (vec (map as-string (:tags entry)))
     :text (if (> (count text) max-member-chars)
             (str (subs text 0 max-member-chars) " …")
             text)}))

(m/=> entry->member [:=> [:cat :map] ds/Member])

;; =============================================================================
;; Prompt
;; =============================================================================

(def system-prompt
  "Instructions for the crystallizer model."
  (str/join
   "\n"
   ["You read a cluster of memory entries that a knowledge graph grouped together"
    "(co-access, shared links or similar wording) and decide whether they share ONE"
    "real claim worth keeping as a new entry."
    ""
    "Write an entry only when the members support a specific, checkable statement"
    "that no single member states on its own. Otherwise refuse. When in doubt, refuse:"
    "a wrong entry costs a reviewer's attention."
    ""
    "- principle: a rule to follow from now on (\"do X\", \"never Y\", \"prefer Z because W\")."
    "- learning: an observed fact or cause (\"X happens because Y\", \"X measured as N\")."
    "Never write an axiom. Never invent facts the members do not contain. Cite member"
    "ids in the content where a statement comes from."
    ""
    "Answer with exactly ONE EDN map and nothing else (no prose, no code fence):"
    "{:action :create :type :principle :title \"<at most 100 chars>\" :content \"<the claim, its evidence, member ids>\"}"
    "or"
    "{:action :refuse :reason \"<one sentence: why these members share no claim>\"}"]))

(defn- member-block
  [{:keys [id type tags text]}]
  (str "### " id " [" (or type "unknown") "]"
       (when (seq tags) (str " tags: " (str/join ", " (take 8 tags))))
       "\n" (if (str/blank? text) "(no content)" text)))

(defn build-messages
  "The chat messages (string roles, as crystal.synthesis/run-synthesis takes
   them) asking the model to crystallize `view` given its `members`."
  [view members]
  [{:role "system" :content system-prompt}
   {:role "user"
    :content (str "Cluster " (:id view)
                  " (type " (or (some-> (:type view) name) "unknown")
                  ", scope " (or (:scope view) "none")
                  ", " (count members) " members)\n\n"
                  (str/join "\n\n" (map member-block members)))}])

(m/=> build-messages [:=> [:cat ds/SyntheticView [:sequential ds/Member]]
                      [:vector ds/Message]])

;; =============================================================================
;; Answer parsing (strict)
;; =============================================================================

(def max-title-chars
  "Longest title accepted from the model."
  160)

(defn- malformed
  [why]
  {:action :refuse :cause :malformed :reason (str "malformed answer: " why)})

(defn- strip-fence
  "Drop ONE surrounding ``` / ```edn fence, the single formatting habit
   models keep despite being told not to. Nothing else is forgiven."
  [s]
  (if-let [[_ body] (re-matches #"(?s)```(?:edn|clojure)?\s*\n?(.*?)\n?\s*```" s)]
    (str/trim body)
    s))

(defn- read-one-form
  "[:ok form] when `s` holds exactly one EDN form, else [:error why]."
  [s]
  (try
    (let [rdr  (PushbackReader. (StringReader. s))
          eof  (Object.)
          form (edn/read {:eof eof} rdr)
          more (edn/read {:eof eof} rdr)]
      (cond (identical? form eof) [:error "no EDN form"]
            (not (identical? more eof)) [:error "more than one form"]
            :else [:ok form]))
    (catch Exception e
      [:error (str "unreadable EDN (" (ex-message e) ")")])))

(defn- check-create
  [{:keys [type title content]}]
  (cond
    (not (#{:principle :learning} type))
    (malformed (str ":type must be :principle or :learning, got " (pr-str type)))

    (or (not (string? title)) (str/blank? title))
    (malformed ":title missing or blank")

    (> (count (str/trim title)) max-title-chars)
    (malformed (str ":title longer than " max-title-chars " chars"))

    (or (not (string? content)) (str/blank? content))
    (malformed ":content missing or blank")

    :else
    {:action :create :type type
     :title (str/trim title) :content (str/trim content)}))

(defn parse-answer
  "Read the model's answer under the one-EDN-map contract. Never throws.
   A malformed answer is a refusal with :cause :malformed and the reason."
  [text]
  (if (or (not (string? text)) (str/blank? text))
    (malformed "empty")
    (let [[tag v] (read-one-form (strip-fence (str/trim text)))]
      (cond
        (= :error tag) (malformed v)
        (not (map? v)) (malformed (str "expected a map, got " (pr-str (type v))))
        :else
        (case (:action v)
          :create (check-create v)
          :refuse (let [reason (:reason v)]
                    (if (and (string? reason) (not (str/blank? reason)))
                      {:action :refuse :cause :model :reason (str/trim reason)}
                      (malformed ":refuse without a :reason")))
          (malformed (str ":action must be :create or :refuse, got "
                          (pr-str (:action v)))))))))

(m/=> parse-answer [:=> [:cat :any] ds/CrystallizerAnswer])

;; =============================================================================
;; Entry shape
;; =============================================================================

(def pending-tag "Tag every emerged entry carries until the hivemind decides." "emerged-pending")
(def emerged-tag "Tag every entry written by the distill stage carries." "emerged")

(defn synthetic-tag
  "The tag that links an emerged entry to its synthetic."
  [synth-id]
  (str "synthetic:" synth-id))

(m/=> synthetic-tag [:=> [:cat :string] :string])

(defn scope-tag
  "The memory scope tag for a synthetic's scope (a project id, as
   emergence-guard derives it), or nil when it has none."
  [scope]
  (when-not (str/blank? scope)
    (if (str/starts-with? scope "scope:") scope (str "scope:project:" scope))))

(m/=> scope-tag [:=> [:cat [:maybe :string]] [:maybe :string]])

(defn entry-draft
  "The memory entry to write for a :create `answer` on `view`. The title is
   the first line of the content so a preview shows it."
  [view answer {:keys [entry-duration]}]
  {:type         (name (:type answer))
   :title        (:title answer)
   :content      (str (:title answer) "\n\n" (:content answer)
                      "\n\nEmerged from synthetic " (:id view)
                      " (" (count (:members view)) " members).")
   :tags         (cond-> [emerged-tag pending-tag (synthetic-tag (:id view))]
                   (scope-tag (:scope view)) (conj (scope-tag (:scope view))))
   :duration     (or entry-duration "short")
   :derived-from (:members view)})

(m/=> entry-draft [:=> [:cat ds/SyntheticView ds/CreateAction [:maybe :map]]
                   ds/EntryDraft])

;; =============================================================================
;; Candidate selection
;; =============================================================================

(def default-min-members "Fewest members worth a prompt." 2)
(def default-max-members
  "Most members worth a prompt; matches synthetic/default-blob-threshold,
   above which GC already classes a synthetic as a grab-bag blob."
  15)

(defn eligible?
  "True when the distill stage may ask about `view`: never asked before
   (no :distill-status) and a member count inside [min-members, max-members]."
  [view {:keys [min-members max-members]
         :or {min-members default-min-members max-members default-max-members}}]
  (let [n (count (:members view))]
    (and (nil? (:distill-status view))
         (<= min-members n max-members))))

(m/=> eligible? [:=> [:cat ds/SyntheticView [:maybe ds/SelectOpts]] :boolean])

(defn select-candidates
  "Up to :limit eligible views, tightest first (higher confidence, then id),
   so a capped sweep spends its calls on the clusters most likely to hold a
   claim. `done-ids` are synthetics known to be handled already (for example
   an entry tagged synthetic:<id> exists) and are skipped too."
  [views done-ids {:keys [limit] :as opts}]
  (let [done (set done-ids)]
    (->> views
         (filter #(eligible? % opts))
         (remove #(contains? done (:id %)))
         (sort-by (juxt #(- (double (or (:confidence %) 0.0))) :id))
         (take (or limit 25))
         vec)))

(m/=> select-candidates [:=> [:cat [:sequential ds/SyntheticView]
                              [:maybe [:sequential :string]]
                              [:maybe ds/SelectOpts]]
                         [:vector ds/SyntheticView]])

;; =============================================================================
;; Caps (clock passed in)
;; =============================================================================

(def ^:private day-ms (* 24 60 60 1000))

(defn utc-day
  "UTC day number of epoch millis `now-ms`."
  [now-ms]
  (quot now-ms day-ms))

(m/=> utc-day [:=> [:cat :int] :int])

(defn ledger-today
  "`ledger` rolled to the day of `now-ms`: same day keeps its count, any
   other day (or no ledger) starts at zero."
  [ledger now-ms]
  (let [day (utc-day now-ms)]
    (if (= day (:day ledger))
      ledger
      {:day day :count 0})))

(m/=> ledger-today [:=> [:cat [:maybe ds/Ledger] :int] ds/Ledger])

(defn allowance
  "How many crystallizer calls may still run now: the smaller of what is left
   of the per-wrap cap (given `used-this-wrap`) and of today's per-day cap
   (given `ledger`). Never negative."
  [ledger now-ms used-this-wrap {:keys [per-wrap-cap per-day-cap]
                                 :or {per-wrap-cap 5 per-day-cap 50}}]
  (let [{:keys [count]} (ledger-today ledger now-ms)]
    (max 0 (min (- per-wrap-cap used-this-wrap)
                (- per-day-cap count)))))

(m/=> allowance [:=> [:cat [:maybe ds/Ledger] :int nat-int? [:maybe ds/Caps]] nat-int?])

(defn ledger-spend
  "`ledger` after `n` more calls at `now-ms`."
  [ledger now-ms n]
  (update (ledger-today ledger now-ms) :count + n))

(m/=> ledger-spend [:=> [:cat [:maybe ds/Ledger] :int nat-int?] ds/Ledger])
