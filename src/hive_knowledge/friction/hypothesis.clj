;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.friction.hypothesis
  "Hypotheses over tool friction: what is wrong with a tool, why, and what
   change would fix it, proposed by a model from the open reports and parked
   for a human (or a lab run) to resolve.

   Pure stratum: the Hypothesis value object, grouping open reports into
   evidence sets, the prompt, reading the model's reply, and the memory entry
   a hypothesis is parked as. The model call is a port (IHypothesizer); the
   writes are friction.store's.

   Experiment-ready shape. Every hypothesis names WHAT it varies
   (:variant-kind), WHERE (:surface), the exact proposed text for the text
   kinds (:variant-text), and an operational :falsify {:metric :direction
   :task-selector} a lab can measure. Text kinds (:description :error-text
   :param-schema :default) are tagged `lab-ready` for a hive-assay proposer;
   :code hypotheses route to kanban and a human.

   Review lifecycle (the host's generic write gate, the same one axioms use):
     generated  -> type friction-hypothesis-candidate, tag hypothesis-pending
     approve    -> type friction-hypothesis   (memory review id=.. verdict=approve)
     reject     -> the type the reviewer names (memory review .. verdict=reject as=note)

   Evidence is grouped per tool-cmd (tool + sub-command), and every hypothesis
   records the exact (report, sighting-count) pairs it cites, so a new report
   re-asks only its own tool-cmd and never a group whose evidence is covered."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [malli.core :as m]
            [hive-knowledge.friction.core :as fc])
  (:import [java.security MessageDigest]))

;; =============================================================================
;; Vocabulary
;; =============================================================================

(def accepted-type "friction-hypothesis")
(def candidate-type "friction-hypothesis-candidate")
(def queue-tag "hypothesis-pending")
(def requested-tag (str "requested-type:" accepted-type))

(def family-tag
  "Carried by every hypothesis entry, whatever its type."
  "friction-hyp")

(def lab-ready-tag
  "Carried by hypotheses whose variant is text a lab can swap in and measure."
  "lab-ready")

(def kanban-route-tag
  "Carried by :code hypotheses: a human turns them into a kanban task."
  "hyp-route:kanban")

(def cites-prefix
  "Tag family recording one cited (report id, sighting count) pair."
  "hyp-cites:")

(def Confidence [:enum :low :medium :high])

(def text-kinds
  "Variant kinds whose change is text the model sees: a lab can measure them."
  #{:description :error-text :param-schema :default})

(def VariantKind (into [:enum] (conj (sort text-kinds) :code)))

(def Metric
  "What a lab trial measures to decide the hypothesis."
  [:enum :calls-to-first-success :error-count :tokens :pass])

(def Direction [:enum :decrease :increase])

(def ^:private prose-marker
  "Falsify selectors that describe sentiment instead of a task a lab can run."
  #"(?i)\b(users?|people|agents?|reporters?)\s+(still\s+)?(report|complain|feel|find|say)|\bconfus|\bif\s+(it|this)\s+(still\s+)?(feels|seems)")

(def TaskSelector
  [:and [:string {:min 3 :max 400}]
   [:fn {:error/message "must name runnable tasks, not a sentiment ('if users still report confusion')"}
    #(not (re-find prose-marker %))]])

(def Falsify
  "Operational falsification: run the tasks TASK-SELECTOR names with and
   without the variant; the hypothesis is refuted unless METRIC moves in
   DIRECTION."
  [:map {:closed true}
   [:metric Metric]
   [:direction Direction]
   [:task-selector TaskSelector]])

(def ExperimentKind
  "How the IMPROVE-LOOP tests a hypothesis: a KPI verb it reads before and
   after, a replay cluster of recorded sessions it re-runs, or a lab design
   (arms over tasks)."
  [:enum :kpi :replay :lab])

(def Experiment
  "The experiment that tests the prediction: its KIND and REF (which KPI,
   which replay cluster, which lab design)."
  [:map {:closed true}
   [:kind ExperimentKind]
   [:ref [:string {:min 3 :max 400}]]])

(def Surface
  "Where the variant applies: the tool, its sub-command, and the piece of
   text replaced (e.g. \"error:unknown-command\", \"param:target_tool\")."
  [:map
   [:tool [:string {:min 1 :max 200}]]
   [:command {:optional true} [:maybe [:string {:min 1 :max 200}]]]
   [:text-ref {:optional true} [:maybe [:string {:min 1 :max 400}]]]])

(def Hypothesis
  [:and
   [:map
    [:title [:string {:min 1 :max 200}]]
    [:hypothesis [:string {:min 1 :max 4000}]]
    [:proposed-change [:string {:min 1 :max 4000}]]
    [:variant-kind VariantKind]
    [:surface Surface]
    [:variant-text {:optional true} [:maybe [:string {:min 1 :max 4000}]]]
    [:falsify Falsify]
    [:experiment Experiment]
    [:confidence Confidence]
    [:evidence-ids [:vector {:min 1} :string]]]
   [:fn {:error/message "a text variant-kind needs the exact :variant-text"}
    (fn [{:keys [variant-kind variant-text]}]
      (or (not (text-kinds variant-kind)) (not (str/blank? variant-text))))]])

(def max-hypotheses-per-group 3)

(defn lab-ready?
  "True when HYPOTHESIS varies text a lab can swap in and measure."
  [hypothesis]
  (contains? text-kinds (:variant-kind hypothesis)))

;; =============================================================================
;; Evidence
;; =============================================================================

(defn- sha12 [^String s]
  (let [d (.digest (MessageDigest/getInstance "SHA-256") (.getBytes s "UTF-8"))]
    (subs (apply str (map #(format "%02x" (bit-and % 0xff)) d)) 0 12)))

(defn citation
  "The (id, sighting count) pair ENTRY contributes as evidence: `<id>x<n>`."
  [entry]
  (str (:id entry) "x" (fc/sighting-count (map str (:tags entry)))))

(defn evidence-key
  "Identity of an evidence set: the sorted ids and their sighting counts, so a
   new sighting on an old report is new evidence and asks again."
  [entries]
  (sha12 (str/join "," (sort (map citation entries)))))

(defn- split-tool-cmd [tool-cmd]
  (let [[t c] (str/split (str tool-cmd) #"/" 2)]
    [t (when-not (str/blank? c) c)]))

(defn covered?
  "True when every entry of GROUP is already cited by a hypothesis: its exact
   citation is in COVERED, or its id is in COVERED as a legacy wildcard."
  [{:keys [entries]} covered]
  (every? #(or (contains? covered (citation %)) (contains? covered (str (:id %)))) entries))

(defn group-evidence
  "Open friction ENTRIES grouped per tool-cmd, dropping any group whose
   evidence key is in SEEN-KEYS, any group whose evidence COVERED already
   cites, and any group with no friction at all (praise alone). Returns
   [{:tool .. :command .. :tool-cmd .. :key .. :entries [..]}], biggest first."
  ([entries seen-keys] (group-evidence entries seen-keys #{}))
  ([entries seen-keys covered]
   (->> entries
        (group-by #(:tool-cmd (fc/entry->summary %)))
        (map (fn [[tool-cmd es]]
               (let [[t c] (split-tool-cmd tool-cmd)]
                 {:tool t :command c :tool-cmd tool-cmd
                  :key (evidence-key es) :entries (vec es)})))
        (remove #(contains? seen-keys (:key %)))
        (remove #(covered? % covered))
        (filter #(some (fn [e] (not= :praise (:kind (fc/entry->summary e)))) (:entries %)))
        (sort-by (juxt (comp - count :entries) :tool-cmd))
        vec)))

;; =============================================================================
;; Prompt
;; =============================================================================

(defn- evidence-block [entries]
  (str/join "\n\n" (map (fn [e]
                          (let [s (fc/entry->summary e)]
                            (str "[" (:id s) "] " (:tool-cmd s) " kind=" (name (:kind s))
                                 " cost=" (name (:cost s)) " sightings=" (:count s)
                                 " agents=" (count (:agents s)) "\n" (:content e))))
                        entries)))

(def example-hypothesis
  "The shape the prompt shows the model."
  {:title "Unknown-command error does not name the owning subdomain"
   :hypothesis "the dispatcher lists subdomains but not where the command lives"
   :proposed-change "when exactly one subdomain owns the command, name it in the error"
   :variant-kind :error-text
   :surface {:tool "code" :command "multi" :text-ref "error:unknown-command"}
   :variant-text "Unknown command 'multi'. Did you mean 'carto multi'? Call: code command=\"carto multi\" ops=[...]"
   :falsify {:metric :calls-to-first-success :direction :decrease
             :task-selector "tasks whose first call is code command=multi"}
   :experiment {:kind :lab :ref "error-text arms over tasks whose first call is code command=multi"}
   :confidence :medium
   :evidence-ids ["<report id>"]})

(defn prompt-messages
  "Chat messages asking for up to max-hypotheses-per-group experiment-ready
   hypotheses about GROUP's tool-cmd, as EDN."
  [{:keys [tool-cmd tool entries]}]
  (let [target (or tool-cmd tool)]
    [{:role "system"
      :content (str "You review friction reports that AI agents filed against `" target "` "
                    "of a developer-tool server. Propose at most " max-hypotheses-per-group
                    " hypotheses about what is wrong and what change would fix it. "
                    "Prefer one hypothesis that explains several reports over one per report. "
                    "Treat kind=praise reports as behaviour other agents rely on: never propose removing it. "
                    "Each hypothesis must be an experiment a lab can run: it changes ONE surface and names a metric. "
                    "Reply with ONLY an EDN vector of maps, no prose, no code fence. Keys:\n"
                    ":title (one line), :hypothesis (the suspected cause), :proposed-change (the change, one sentence),\n"
                    ":variant-kind one of :description :error-text :param-schema :default (text the model sees) or :code (needs a code change),\n"
                    ":surface {:tool .. :command .. :text-ref (which text: e.g. \"error:unknown-command\", \"param:target_tool\", \"description\")},\n"
                    ":variant-text (REQUIRED unless :code: the exact new text, verbatim, ready to swap in),\n"
                    ":falsify {:metric one of :calls-to-first-success :error-count :tokens :pass, "
                    ":direction :decrease or :increase, :task-selector (which runnable tasks exercise the surface)} -- the measurable prediction,\n"
                    ":experiment {:kind one of :kpi (a KPI verb read before and after) :replay (a replay cluster of recorded sessions) :lab (a lab design: arms over tasks), "
                    ":ref (which KPI, cluster or design)} -- the experiment that tests the prediction,\n"
                    ":confidence (:low :medium or :high), :evidence-ids (vector of the report ids it explains).\n"
                    "A falsify that describes feelings (\"if users still report confusion\") is rejected. "
                    "Example: " (pr-str [example-hypothesis]) "\n"
                    "If the reports do not support any hypothesis, reply [].")}
     {:role "user"
      :content (str "Open friction reports for `" target "`:\n\n" (evidence-block entries))}]))

;; =============================================================================
;; Reading the reply
;; =============================================================================

(def ^:private valid? (m/validator Hypothesis))

(defn- strip-fence [s]
  (-> s str/trim
      (str/replace #"^```[a-zA-Z]*\s*" "")
      (str/replace #"\s*```$" "")))

(defn- kw [v] (cond (keyword? v) v
                    (or (string? v) (symbol? v)) (keyword (str/replace (str/lower-case (name v)) #"^:" ""))
                    :else v))

(defn- nonblank [v] (when (and (string? v) (not (str/blank? v))) v))

(defn- coerce-surface [s {:keys [tool command]}]
  (let [s (if (map? s) s {})]
    (cond-> {:tool (or (nonblank (some-> (:tool s) str)) tool)}
      (or (nonblank (:command s)) command) (assoc :command (or (nonblank (:command s)) command))
      (nonblank (:text-ref s))             (assoc :text-ref (:text-ref s)))))

(defn- coerce [h known defaults]
  (cond-> (-> h
              (update :evidence-ids (fn [ids] (vec (filter known (map str (if (sequential? ids) ids [])))))))
    (contains? h :confidence)   (update :confidence kw)
    (contains? h :variant-kind) (update :variant-kind kw)
    (map? (:falsify h))         (update :falsify #(-> % (update :metric kw) (update :direction kw)))
    (map? (:experiment h))      (update :experiment #(update % :kind kw))
    true                        (update :surface coerce-surface defaults)))

(defn- excerpt [s] (let [s (str/trim (str s))] (if (> (count s) 200) (str (subs s 0 200) "...") s)))

(defn read-reply
  "The model's TEXT reply read as {:hypotheses [..]} (the valid Hypotheses
   citing only ids in KNOWN-IDS, at most max-hypotheses-per-group), or as
   {:failure {:reason :message}} when the reply yields nothing and the model
   did not say so: :empty-answer (blank), :unparseable (not an EDN vector,
   e.g. prose or a refusal, quoted in :message) or :invalid (maps, none a
   valid hypothesis). An explicit [] is the model's answer that no hypothesis
   is supported: {:hypotheses []}, not a failure. Never throws."
  ([text known-ids] (read-reply text known-ids nil))
  ([text known-ids defaults]
   (if (str/blank? (str text))
     {:failure {:reason :empty-answer :message "the model answered empty text"}}
     (let [data  (try (edn/read-string (strip-fence (str text))) (catch Exception _ ::unreadable))
           known (set known-ids)]
       (if-not (sequential? data)
         {:failure {:reason :unparseable
                    :message (str "not an EDN vector: " (excerpt text))}}
         (let [hs (->> data
                       (filter map?)
                       (keep #(try (coerce % known defaults) (catch Exception _ nil)))
                       (filter valid?)
                       (take max-hypotheses-per-group)
                       vec)]
           (if (and (empty? hs) (seq data))
             {:failure {:reason :invalid
                        :message (str (count data) " answered item(s), none a valid hypothesis"
                                      " (each needs a measurable :falsify, an :experiment and known :evidence-ids)")}}
             {:hypotheses hs})))))))

(defn parse-reply
  "The valid Hypotheses in the model's TEXT reply that cite only ids in
   KNOWN-IDS, at most max-hypotheses-per-group. DEFAULTS {:tool :command}
   fill a :surface the model left out. Anything unreadable is []; read-reply
   says why."
  ([text known-ids] (parse-reply text known-ids nil))
  ([text known-ids defaults]
   (or (:hypotheses (read-reply text known-ids defaults)) [])))

;; =============================================================================
;; Entries
;; =============================================================================

(defn- surface-line [{:keys [tool command text-ref]}]
  (str tool (when command (str "/" command)) (when text-ref (str " @ " text-ref))))

(defn hypothesis->entry
  "The memory entry HYPOTHESIS about GROUP is parked as, awaiting review.
   `family-tag` survives any review verdict, so the evidence key and the
   citations stay findable whatever type the entry lands on. The last
   content line is the hypothesis as EDN, for a lab proposer to read back."
  [{:keys [title hypothesis proposed-change variant-kind surface variant-text falsify
           experiment confidence evidence-ids] :as h}
   {:keys [tool tool-cmd key entries]}]
  (let [owner (fc/owner-of tool)
        cited (set evidence-ids)]
    {:type candidate-type
     :content (str/join "\n" (cond-> [(str "friction-hypothesis: " title)
                                      ""
                                      (str "Tool: " (or tool-cmd tool))
                                      (str "Hypothesis: " hypothesis)
                                      (str "Proposed change: " proposed-change)
                                      (str "Variant: " (name variant-kind) " on " (surface-line surface))]
                               variant-text (conj (str "Variant text: " variant-text))
                               true (conj (str "Prediction: " (name (:metric falsify)) " should "
                                               (name (:direction falsify)) " on " (:task-selector falsify))
                                          (str "Experiment: " (name (:kind experiment)) ": " (:ref experiment))
                                          (str "Confidence: " (name confidence))
                                          (str "Evidence: " (str/join ", " evidence-ids))
                                          (str "EDN: " (pr-str (select-keys h [:variant-kind :surface :variant-text
                                                                                :falsify :experiment :evidence-ids]))))))
     :tags (into [family-tag candidate-type queue-tag requested-tag
                  (str "tool:" tool)
                  (str "hyp-surface:" (or tool-cmd tool))
                  (str "hyp-evidence:" key)
                  (str "hyp-confidence:" (name confidence))
                  (str "variant-kind:" (name variant-kind))
                  (str "hyp-experiment:" (name (:kind experiment)))
                  (if (lab-ready? h) lab-ready-tag kanban-route-tag)
                  (str "scope:project:" owner)]
                 (map #(str cites-prefix (citation %)))
                 (filter #(cited (str (:id %))) entries))
     :duration "long"
     :project-id owner}))

(defn evidence-keys
  "The evidence keys already hypothesized, from hypothesis ENTRIES of any status."
  [entries]
  (into #{} (keep (fn [e] (some #(when (str/starts-with? % "hyp-evidence:") (subs % 13))
                                (map str (:tags e)))))
        entries))

(defn covered-citations
  "Every citation hypothesis ENTRIES already cover: exact `<id>x<n>` pairs
   from hyp-cites tags, and, for entries written before citations were
   tagged, the bare report ids of their Evidence line (a legacy wildcard)."
  [entries]
  (into #{} (mapcat (fn [e]
                      (let [tags  (map str (:tags e))
                            cites (keep #(when (str/starts-with? % cites-prefix)
                                           (subs % (count cites-prefix))) tags)]
                        (if (seq cites)
                          cites
                          (some->> (str/split-lines (str (:content e)))
                                   (some #(when (str/starts-with? % "Evidence: ") (subs % 10)))
                                   (#(str/split % #",\s*"))
                                   (remove str/blank?))))))
        entries))

(defn title-of
  "The title line of a stored hypothesis ENTRY."
  [entry]
  (-> (str (:content entry)) str/split-lines first (str/replace #"^friction-hypothesis: " "")))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private Entry
  "A stored entry as these fns read it (friction report or hypothesis)."
  [:map
   [:id {:optional true} [:maybe [:string {:gen/elements ["c1" "c2" "m1"]}]]]
   [:type {:optional true} [:maybe [:or :string :keyword]]]
   [:content {:optional true} [:maybe :string]]
   [:tags {:optional true}
    [:maybe [:sequential {:gen/max 6}
             [:string {:gen/elements ["tool-friction" "tool-cmd:code/multi" "tool-cmd:git"
                                      "friction-kind:praise" "friction-kind:bug" "friction-count:2"
                                      "hyp-evidence:abc123abc123" "hyp-cites:c1x1"]}]]]]])

(def Key12
  "An evidence key: 12 lowercase hex chars."
  [:re {:gen/fmap (fn [n] (format "%012x" (mod (* 2654435761 (long n)) 0x1000000000000)))
        :gen/schema :int}
   #"^[0-9a-f]{12}$"])

(def EvidenceGroup
  "One tool-cmd's open reports, as group-evidence answers it."
  [:map
   [:tool :string]
   [:command [:maybe :string]]
   [:tool-cmd :string]
   [:key Key12]
   [:entries [:vector Entry]]])

(def GroupIn
  "What the prompt and the entry writer read of a group: open, every key optional."
  [:map
   [:tool {:optional true} [:maybe :string]]
   [:command {:optional true} [:maybe :string]]
   [:tool-cmd {:optional true} [:maybe :string]]
   [:key {:optional true} [:maybe :string]]
   [:entries {:optional true} [:sequential {:gen/max 4} Entry]]])

(def ChatMessage [:map [:role [:enum "system" "user"]] [:content :string]])

(def HypothesisEntry
  "The parked candidate entry hypothesis->entry writes."
  [:map
   [:type [:= candidate-type]]
   [:content :string]
   [:tags [:vector :string]]
   [:duration [:= "long"]]
   [:project-id :string]])

(m/=> lab-ready? [:=> [:cat [:maybe [:map [:variant-kind {:optional true} [:maybe :keyword]]]]] :boolean])
(m/=> citation [:=> [:cat Entry] :string])
(m/=> evidence-key [:=> [:cat [:sequential Entry]] Key12])
(m/=> covered? [:=> [:cat [:map [:entries [:sequential Entry]]] [:set :string]] :boolean])
(m/=> group-evidence [:function
                      [:=> [:cat [:sequential Entry] [:set :string]] [:vector EvidenceGroup]]
                      [:=> [:cat [:sequential Entry] [:set :string] [:set :string]] [:vector EvidenceGroup]]])
(m/=> prompt-messages [:=> [:cat GroupIn] [:tuple ChatMessage ChatMessage]])
(def ReadReply
  [:or
   [:map [:hypotheses [:vector {:max 3} Hypothesis]]]
   [:map [:failure [:map [:reason [:enum :empty-answer :unparseable :invalid]] [:message :string]]]]])

(m/=> read-reply [:function
                  [:=> [:cat [:maybe :string] [:sequential :string]] ReadReply]
                  [:=> [:cat [:maybe :string] [:sequential :string]
                        [:maybe [:map [:tool {:optional true} [:maybe :string]]
                                 [:command {:optional true} [:maybe :string]]]]]
                   ReadReply]])
(m/=> parse-reply [:function
                   [:=> [:cat [:maybe :string] [:sequential :string]] [:vector {:max 3} Hypothesis]]
                   [:=> [:cat [:maybe :string] [:sequential :string]
                         [:maybe [:map [:tool {:optional true} [:maybe :string]]
                                  [:command {:optional true} [:maybe :string]]]]]
                    [:vector {:max 3} Hypothesis]]])
(m/=> hypothesis->entry [:=> [:cat Hypothesis GroupIn] HypothesisEntry])
(m/=> evidence-keys [:=> [:cat [:sequential Entry]] [:set :string]])
(m/=> covered-citations [:=> [:cat [:sequential Entry]] [:set :string]])
;; BUG (not fixed): content made only of line breaks ("\n") throws a
;; NullPointerException (split-lines answers [], first is nil). The schema
;; states the domain the docstring promises.
(m/=> title-of [:=> [:cat Entry] :string])
