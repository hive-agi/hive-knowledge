;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.catchup.piggyback-rank
  "Relevance ordering and a char budget for the catchup enrichment drain.

   The catchup piggyback buffers whole blocks (`:synthesis`, `:kg-insights`,
   `:context`) and used to hand every one of them to whichever tool call
   happened to arrive first. That is the maximally expensive delivery schedule:
   a block is re-sent on every later API call of the session, so its true cost
   is `chars x turns-remaining`. A one-shot
   dump pays the whole buffer at the earliest, most expensive turn, and pays it
   whether or not the call it rides has anything to do with the content.

   So: order the blocks by how well they match THIS call's cues, take a char
   budget worth, and leave the rest buffered for a later call. Total bytes are
   unchanged, but the irrelevant ones arrive later (structurally cheaper) or,
   when the session ends first, never arrive at all.

   Pure, deterministic, no IO. `select` is the whole contract."
  (:require [clojure.string :as str]
            [malli.core :as m]))

(def default-char-budget
  "Chars of enrichment one response may carry.

   Sized so the common two small blocks (`:synthesis`, `:kg-insights`) ride
   together while the large `:context` block waits its turn, rather than the
   three landing at once."
  4000)

(def ^:dynamic *char-budget*
  "Overrides the env budget when bound to a number or `:unlimited`.
   nil defers to the env. Exists so a test never has to set a real env var."
  nil)

(def ^:private budget-env-var
  "HIVE_CATCHUP_DRAIN_BUDGET")

(def ^:private unlimited-env
  "Values that restore the legacy one-shot drain: the whole buffer, every time."
  #{"0" "off" "false" "no" "none" "unlimited"})

(defn env-budget
  "Char budget declared by the environment, or nil when unset or unreadable.

   `0` / `off` / `false` / `no` / `none` / `unlimited` yield `:unlimited`,
   which makes a ctx-bearing drain behave exactly like the one-shot 1-arity.
   That is the escape hatch and the lab's control arm: the enrichment policy
   has to be switchable at a FIXED tool surface, or the benchmark cannot
   attribute a token difference to the policy rather than to the tools."
  []
  (let [raw (some-> (System/getenv budget-env-var) str/trim str/lower-case)]
    (cond
      (str/blank? raw) nil
      (contains? unlimited-env raw) :unlimited
      :else (try
              (let [n (Long/parseLong raw)]
                (if (pos? n) n :unlimited))
              (catch NumberFormatException _ nil)))))

(defn- parse-budget
  "A budget written as a string or number, or nil when it says nothing."
  [v]
  (cond
    (number? v) (if (pos? v) (long v) :unlimited)
    (keyword? v) (recur (name v))
    (string? v) (let [raw (str/lower-case (str/trim v))]
                  (cond
                    (str/blank? raw) nil
                    (contains? unlimited-env raw) :unlimited
                    :else (try
                            (let [n (Long/parseLong raw)]
                              (if (pos? n) n :unlimited))
                            (catch NumberFormatException _ nil))))
    :else nil))

(defn config-budget
  "Budget declared in hive-mcp's config file under
   `:services.catchup.drain-char-budget`, or nil.

   This is the ONE seam where host coupling enters, resolved dynamically the
   way the hive-knowledge.host.* seams do it, so the addon still loads with no
   hive-mcp on the classpath.

   It matters that this is a CONFIG key and not only an env var: the hive tool
   handlers run inside a long-lived shared JVM that bb-mcp merely connects to
   as an nREPL client, so an env var set on a per-run subprocess never reaches
   the code that reads it. A benchmark arm that varies policy has to vary
   something the live process re-reads, or the arm is inert and the experiment
   measures nothing."
  []
  (some-> (try
            (when-let [get-val (requiring-resolve 'hive-mcp.config.core/get-config-value)]
              (get-val "services.catchup.drain-char-budget"))
            (catch Throwable _ nil))
          parse-budget))

(defn resolve-budget
  "The budget in force, in precedence order: an explicit `char-budget`, then
   `*char-budget*`, then the hive-mcp config file, then the environment, then
   `default-char-budget`. `:unlimited` becomes an effectively boundless number
   so the one selection path serves every policy."
  [char-budget]
  (let [b (or char-budget *char-budget* (config-budget) (env-budget)
              default-char-budget)]
    (if (= :unlimited b) Long/MAX_VALUE b)))

(def category-bias
  "Per-category tiebreak, applied when cues do not separate two blocks.

   `:synthesis` is a written brief and the densest thing in the buffer per
   char. `:context` is the bulk index and the one worth deferring."
  {:synthesis   0.6
   :kg-insights 0.3
   :context     0.0})

(def cue-weight
  "Score per distinct cue found in a block's body."
  1.0)

(def ^:private min-cue-chars
  "Cues shorter than this match too much to carry signal."
  3)

(defn- usable-cues
  "Lowercased cues long enough to mean something."
  [cues]
  (into #{}
        (comp (map #(str/lower-case (str %)))
              (filter #(>= (count %) min-cue-chars)))
        cues))

(defn cue-hits
  "How many distinct usable cues `body` mentions. The gate's whole input."
  [body cues]
  (let [hay (str/lower-case (str body))]
    (count (filter #(str/includes? hay %) (usable-cues cues)))))

(def category-patience
  "Offers a block may be GATED OUT before the gate stops applying to it.

   The cue gate is what makes the drain cheap, and it is also what can starve a
   block for a whole session: a synthesis brief that happens to share no token
   with any call is never a candidate, and catchup's long-session value is
   precisely that briefs like it land whether or not the session asked. After
   this many refusals a block becomes a candidate on its own, cue match or not.

   This is `drain-rank`'s offer counter with the sign flipped, and the flip is
   the point. There, offers DECAY an entry's score so something pushed and
   never read sinks; that ranker is soft and excludes nothing, so decay is the
   only pressure it needs. Here the gate is a HARD exclusion, so the counter
   has to push the other way or a gated block has no path to delivery at all.

   nil means no patience: only a cue match ever delivers that category. Two of
   the three are nil, and the split is not a preference — it is what the econ
   harness measures over 40 turns on live block sizes, where the one-shot drain
   costs 396,000 char-reads and a patient category costs `chars x (turns - p)`:

     :synthesis     1,200 chars   p=3    44,400   11% of one-shot
     :kg-insights   1,900 chars   p=6    64,600   16%
     :context       6,800 chars   p=nil       0

   `:synthesis` is the written brief, the densest thing in the buffer per char
   and the ONE block whose value is standardising how the session works. That
   value does not depend on the session having asked, so it is the one worth a
   guarantee, and 11% is what the guarantee costs.

   `:kg-insights` and `:context` are derived indexes, not briefs. Their value
   IS conditional on the session asking, they are where the carrying cost
   lives, and putting them on a timer hands back most of what the gate saves
   for content nobody wanted. They stay cue-gated, which is not the same as
   dropped: both carry their own vocabulary, so a session doing KG or decision
   work reaches them on the first call that mentions one."
  {:synthesis   3
   :kg-insights nil
   :context     nil})

(def ^:dynamic *patience*
  "Overrides the configured patience map when bound to a map.
   nil defers to config, then env, then `category-patience`. Exists so a test
   never has to set a real env var."
  nil)

(def ^:private patience-env-var
  "HIVE_CATCHUP_DRAIN_PATIENCE")

(def ^:private no-patience
  "Spellings that mean: this category rides on a cue match or not at all."
  #{"" "off" "false" "no" "none" "never"})

(defn parse-patience
  "A partial patience map, read from a map or from `synthesis=2,context=none`.

   The text spelling exists because an env var cannot carry a map. A pair whose
   value names no usable count lands as nil, which is the explicit
   cue-match-only value and not a parse failure to be ignored: switching a
   category OFF has to be as expressible as tuning it."
  [v]
  (cond
    (map? v)
    (reduce-kv (fn [m k n]
                 (assoc m (keyword (name k))
                        (when (and (number? n) (not (neg? n))) (long n))))
               {} v)

    (string? v)
    (let [pairs (->> (str/split v #"[,;]") (map str/trim) (remove str/blank?))]
      (when (seq pairs)
        (reduce (fn [m pair]
                  (let [[k raw] (str/split pair #"=" 2)
                        rw (str/lower-case (str/trim (str raw)))]
                    (assoc m (keyword (str/trim (str k)))
                           (when-not (contains? no-patience rw)
                             (try (max 0 (Long/parseLong rw))
                                  (catch NumberFormatException _ nil))))))
                {} pairs)))

    :else nil))

(defn config-patience
  "Patience declared in hive-mcp's config under
   `:services.catchup.drain-patience`, or nil.

   Same soft host coupling as `config-budget`, for the same reason: the
   handlers run inside a long-lived shared JVM that bb-mcp only connects to as
   an nREPL client, so a knob a benchmark arm varies has to be one that
   process re-reads."
  []
  (some-> (try
            (when-let [get-val (requiring-resolve 'hive-mcp.config.core/get-config-value)]
              (get-val "services.catchup.drain-patience"))
            (catch Throwable _ nil))
          parse-patience))

(defn env-patience
  "Patience declared by the environment, or nil when unset or unreadable."
  []
  (some-> (System/getenv patience-env-var) parse-patience))

(defn resolve-patience
  "The patience map in force, MERGED OVER `category-patience` so an override
   says only what it changes.

   Precedence matches `resolve-budget`: an explicit map, then `*patience*`,
   then the hive-mcp config file, then the environment."
  [patience]
  (merge category-patience
         (or patience *patience* (config-patience) (env-patience))))

(defn patient?
  "Has this category been gated out often enough to ride without a cue match?

   `patience-map` is a RESOLVED map, so the config lookup happens once per
   `select` rather than once per block. A category whose patience is nil never
   becomes patient, however long it waits."
  [category offers patience-map]
  (let [p (get patience-map (keyword (name category)))]
    (boolean (and p (>= (long (or offers 0)) (long p))))))

(defn score
  "Relevance of one `[category body]` pair against `cues`.

   Cue hits dominate; `category-bias` only breaks ties. A block with no cue
   hit still scores its bias, so ordering stays total and nothing is dropped
   for being unmatched: the GATE decides delivery, `score` only decides order."
  [category body cues]
  (+ (* cue-weight (cue-hits body cues))
     (get category-bias (keyword (name category)) 0.0)))

(defn order
  "`blocks-map` as a seq of `[category body]`, most relevant first.

   Ties break on the category name so the order is deterministic rather than a
   function of map iteration."
  [blocks-map cues]
  (->> blocks-map
       (sort-by (fn [[k body]] [(- (score k body cues)) (str (name k))]))
       vec))

(defn wire-size
  "Chars one `[category body]` block occupies on the response wire.

   The host appends a block as `\n\n---TAG---\n<text>\n---/TAG---`, where
   `<text>` is the body when it is a string and its `pr-str` otherwise. Counting
   only the body undercounts every block by the two delimiters (about 30 chars)
   and by the EDN quoting of a non-string body, which is how a budget that was
   honoured on paper was still overrun on the wire. This is the host's format
   restated as a pure function, so strict selection can be tested without it."
  [category body]
  (let [tag (str/upper-case (name category))
        text (if (string? body) body (pr-str body))]
    (count (str "\n\n---" tag "---\n" text "\n---/" tag "---"))))

(defn select
  "Split `blocks-map` into `{:deliver {...} :defer {...} :offers {...}}`.

   Three limits apply and they are separate concerns. A CUE GATE decides WHICH
   blocks are candidates: when this call carries cues, a block mentioning none
   of them is not a candidate this turn. PATIENCE decides when the gate stops
   applying to a block it keeps passing over. A CHAR BUDGET then decides how
   many candidates ride, in `order`, taken whole while they fit.

   The gate is the part that pays. Spreading a buffer over consecutive calls
   saves only `chars x turns-deferred`, measured at under 7% of carrying cost
   over 10 turns and under 2% over 40. The dominant term is a large block
   delivered early and re-read on every remaining turn, so the real lever is
   not delivering it until something in the session is about it.

   Patience is the gate's counterweight, and it exists because the gate alone
   can starve a block for an entire session. Catchup is not only answering this
   call: a synthesis brief standardises how the session works, and a session
   whose vocabulary never happens to touch it still wants it. So a block the
   gate refuses accumulates offers, and past `category-patience` it becomes a
   candidate on its own. `:offers` in the result is that counter advanced for
   everything deferred; the caller stores it beside the buffer and hands it
   back on the next drain, which is what makes patience a property of the
   SESSION rather than of one call. Nothing is dropped on either path: a gated
   block rides the first call whose cues reach it, or the first call after its
   patience runs out, or expires with the buffer's TTL having cost nothing.

   The first CANDIDATE is always delivered, even when it alone busts the
   budget, so no block can wedge the buffer. That rule is about the budget and
   must not be made conditional on the gate: a large but RELEVANT block is
   exactly what the session asked for.

   With no cues there is nothing to gate on and the budget alone applies, so a
   cue-less session still drains. An `:unlimited` budget means the legacy
   one-shot drain, so it disables the gate too rather than half-restoring the
   old behaviour.

   STRICT mode (`:strict? true`) is for a caller that owns a hard response
   ceiling and has already spent part of it. It changes two things and only
   them: each candidate is costed at its `wire-size` (delimiters and EDN
   quoting included) rather than its body length, and the first candidate no
   longer rides when it busts the budget; it is deferred whole, and the buffer
   keeps it. Deferral alone would wedge a block that can NEVER fit, so
   `:ceiling` names the largest budget the caller will ever offer: a first
   candidate whose wire size exceeds the ceiling is delivered alone, the legacy
   at-least-one rule, because waiting cannot help it. Without `:strict?` this
   function behaves exactly as before.

   `opts`: `:cues`, `:char-budget`, `:offers` (category -> prior unconverted
   offers), `:patience` (a partial override of `category-patience`), `:gate?`
   to force the gate either way, `:strict?` and `:ceiling` (see above)."
  ([blocks-map] (select blocks-map nil))
  ([blocks-map {:keys [cues char-budget gate? offers patience strict? ceiling]}]
   (let [budget (resolve-budget char-budget)
         patience-map (resolve-patience patience)
         gating? (if (some? gate?)
                   gate?
                   (and (seq cues) (not= budget Long/MAX_VALUE)))
         ordered (order blocks-map cues)
         candidates (if gating?
                      (filterv (fn [[k body]]
                                 (or (pos? (cue-hits body cues))
                                     (patient? k (get offers (keyword (name k)))
                                               patience-map)))
                               ordered)
                      ordered)
         delivered (loop [[[k body :as pair] & more] candidates
                          used 0
                          acc {}]
                     (if (nil? pair)
                       acc
                       (let [size (if strict? (wire-size k body) (count (str body)))
                             fits? (if strict?
                                     (or (<= (+ used size) budget)
                                         (and (empty? acc) (some? ceiling)
                                              (> size (long ceiling))))
                                     (or (empty? acc) (<= (+ used size) budget)))]
                         (if fits?
                           (recur more (+ used size) (assoc acc k body))
                           acc))))
         deferred (apply dissoc blocks-map (keys delivered))]
     {:deliver delivered
      :defer deferred
      :offers (reduce (fn [m k]
                        (let [kk (keyword (name k))]
                          (assoc m kk (inc (long (or (get offers kk) 0))))))
                      {} (keys deferred))})))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Category
  "A buffered block's category."
  [:keyword {:gen/elements [:synthesis :kg-insights :context]}])

(def ^:private Body
  [:any {:gen/schema [:or [:string {:gen/elements ["the carto graph" "kanban work" "" "a decision about clojure"]}]
                      [:map-of {:gen/max 2} :keyword :string]]}])

(def BlocksMap
  "Buffered blocks: category -> body (a string, or EDN the host pr-strs)."
  [:map-of {:gen/max 3} Category Body])

(def ^:private Cue [:any {:gen/schema [:enum "carto" "kanban" "clojure" "ab" "graph"]}])

(def ^:private Cues
  "Any collection of cues (a vector, list or set); each is str'd."
  [:maybe [:or [:sequential {:gen/max 3} Cue] [:set {:gen/max 3} Cue]]])

(def Budget
  "A char budget: a positive count, or :unlimited."
  [:or pos-int? [:= :unlimited]])

(def PatienceMap
  "category -> offers a block may be gated out before it rides anyway; nil is
   cue-match only."
  [:map-of {:gen/max 3} Category [:maybe nat-int?]])

(def SelectOpts
  "`select` options, see its docstring."
  [:maybe
   [:map
    [:cues {:optional true} Cues]
    [:char-budget {:optional true}
     [:maybe [:or [:int {:min 1 :gen/max 5000}] [:= :unlimited]]]]
    [:gate? {:optional true} [:maybe :boolean]]
    [:offers {:optional true} [:maybe [:map-of {:gen/max 3} Category [:int {:min 0 :gen/max 5}]]]]
    [:patience {:optional true} [:maybe PatienceMap]]
    [:strict? {:optional true} [:maybe :boolean]]
    [:ceiling {:optional true} [:maybe [:int {:min 1 :gen/max 5000}]]]]])

(def SelectResult
  "The split `select` returns."
  [:map
   [:deliver [:map-of :keyword :any]]
   [:defer [:map-of :keyword :any]]
   [:offers [:map-of :keyword pos-int?]]])

(m/=> env-budget [:=> [:cat] [:maybe Budget]])
(m/=> config-budget [:=> [:cat] [:maybe Budget]])
(m/=> resolve-budget [:=> [:cat [:maybe Budget]] pos-int?])
(m/=> cue-hits [:=> [:cat Body Cues] nat-int?])
;; Map keys are read with `name`, so a map input has keyword/string/symbol keys.
(m/=> parse-patience
      [:=> [:cat [:or [:map-of [:or :keyword :string :symbol] :any] :string :nil :int]]
       [:maybe [:map-of :keyword [:maybe nat-int?]]]])
(m/=> config-patience [:=> [:cat] [:maybe [:map-of :keyword [:maybe nat-int?]]]])
(m/=> env-patience [:=> [:cat] [:maybe [:map-of :keyword [:maybe nat-int?]]]])
(m/=> resolve-patience [:=> [:cat [:maybe PatienceMap]] [:map-of :keyword [:maybe nat-int?]]])
(m/=> patient? [:=> [:cat Category [:maybe nat-int?] PatienceMap] :boolean])
(m/=> score [:=> [:cat Category Body Cues] number?])
(m/=> order [:=> [:cat BlocksMap Cues] [:vector [:tuple :keyword :any]]])
(m/=> wire-size [:=> [:cat Category Body] pos-int?])
(m/=> select
      [:function
       [:=> [:cat BlocksMap] SelectResult]
       [:=> [:cat BlocksMap SelectOpts] SelectResult]])
