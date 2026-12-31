(ns hive-knowledge.crystal.lifecycle-schema
  "Value objects of the crystal lifecycle stratum: the session tracker, the
   wrap summarizers, LLM synthesis, wrap-time claims, the lifecycle hooks
   (promotion, decay, cross-pollination) and auto-KG edge building.

   Pure data. No I/O. The contracts in session, summarize, synthesis, claims,
   hooks and tools read these defs; the trifecta tests synthesize generators
   and mutants from them. The pure stratum's shapes live in
   `hive-knowledge.crystal.schema`.")

;; =============================================================================
;; Shared
;; =============================================================================

(def AnyColl
  "A seq the body reads with `filter`, `keep`, `vec` or `count`; nil counts as
   empty."
  [:maybe [:sequential :any]])

(def StringColl
  "Tags read with `some`: a vector, a list or a set; nil counts as empty."
  [:maybe [:or [:sequential :string] [:set :string]]])

(def Tags [:vector :string])

;; =============================================================================
;; session
;; =============================================================================

(def Instant
  "A java.time.Instant, as the session tracker records it."
  [:fn {:gen/schema [:int {:min 0 :max 4102444800}]
        :gen/fmap   #(java.time.Instant/ofEpochSecond %)}
   #(instance? java.time.Instant %)])

(def SessionDate
  "`session/session-id`: today, yyyy-MM-dd."
  [:re #"^\d{4}-\d{2}-\d{2}$"])

(def SessionTag
  "A `session:<date>` scope tag."
  [:re #"^session:"])

(def AgentKey
  "An agent id; nil means the global slot."
  [:maybe [:or :string :keyword]])

(def SessionTracker
  "Agent key -> recorded start Instant."
  [:map-of :any Instant])

(def SessionTiming
  "What `session/session-timing-metadata` returns."
  [:map
   [:session-start [:maybe :string]]
   [:session-end :string]
   [:duration-minutes :int]])

;; =============================================================================
;; summarize
;; =============================================================================

(def MemoryNote
  "A memory entry the summarizers hand back for the host to write."
  [:map
   [:type [:= :note]]
   [:content :string]
   [:tags Tags]
   [:duration [:enum :ephemeral :short]]])

(def SynthesisMeta
  [:map [:model [:maybe :string]] [:latency-ms :int] [:attempts [:maybe :int]]])

(def WrapNote
  "A wrap entry: a MemoryNote, plus :synthesis-meta when an LLM wrote it."
  [:map
   [:type [:= :note]]
   [:content :string]
   [:tags Tags]
   [:duration [:enum :ephemeral :short]]
   [:synthesis-meta {:optional true} SynthesisMeta]])

(def CompletedTask
  "A kanban task as `summarize/task-to-progress-note` reads it. Every value is
   only `str`-ed into the note."
  [:map
   [:title {:optional true} :any]
   [:context {:optional true} :any]
   [:priority {:optional true} :any]
   [:started {:optional true} :any]
   [:completed-at {:optional true} :any]])

(def Note
  "A progress note: a map carrying :content and/or :title (and the :tags the
   completed-task count reads). A map :content is summarized from its own
   :title / :task-type."
  [:map
   [:content {:optional true}
    [:maybe [:or :string
             [:map
              [:title {:optional true} [:maybe :string]]
              [:task-type {:optional true} [:maybe :string]]]]]]
   [:title {:optional true} [:maybe :string]]
   [:tags {:optional true} [:maybe [:sequential :string]]]])

(def Notes
  "Raw notes: anything that is not a map is dropped."
  [:maybe [:sequential [:or Note :string :nil]]])

(def MemoryActivity
  "What `summarize/summarize-memory-activity` reads: two counters, and
   optionally the harvested shouts."
  [:map
   [:created {:optional true} [:maybe :int]]
   [:accessed {:optional true} [:maybe :int]]
   [:hivemind-messages {:optional true} AnyColl]])

(def Harvested
  "The 3rd argument of `summarize-session-progress`: the full harvested map
   (FOSS/addon protocol), or a bare shout sequence, or nil."
  [:maybe
   [:or
    [:map
     [:hivemind-messages {:optional true} AnyColl]
     [:completed-tasks {:optional true} AnyColl]]
    [:sequential :any]]])

(def SynthesisInput
  "`summarize/build-synthesis-input`: the harvested map with its four
   normalized fields overridden."
  [:map
   [:progress-notes [:vector :map]]
   [:completed-tasks [:vector :any]]
   [:git-commits [:vector :any]]
   [:hivemind-messages [:vector :any]]])

;; =============================================================================
;; synthesis
;; =============================================================================

(def ModelEntry
  "One [provider model] entry of the synthesis chain. An unprefixed model with
   no configured backend has a nil provider."
  [:tuple [:maybe :keyword] :string])

(def ModelChain [:maybe [:sequential ModelEntry]])

(def Message
  "One chat message sent to a provider."
  [:map [:role :string] [:content :string]])

(def SynthesisDeps
  "The ports synthesis calls a provider through. Every key is optional: an
   absent one falls back to the host (see `synthesis/host-synthesis-deps`)."
  [:maybe
   [:map
    [:gate {:optional true} :any]
    [:btype {:optional true} [:maybe :keyword]]
    [:backend-for {:optional true} [:maybe ifn?]]
    [:models {:optional true} ModelChain]
    [:chat {:optional true} [:maybe ifn?]]
    [:attempt {:optional true} [:maybe ifn?]]
    [:get-memory-entry {:optional true} [:maybe ifn?]]
    [:claims-fn {:optional true} [:maybe ifn?]]]])

(def HostSynthesisDeps
  "What `synthesis/host-synthesis-deps` builds. The gate is the host's opaque
   ILlmGate (nil when hive.cloak is absent)."
  [:map
   [:gate :any]
   [:btype [:maybe :keyword]]
   [:backend-for ifn?]
   [:models [:vector ModelEntry]]])

(def SynthesisResult
  "`synthesis/run-synthesis`: the first success, the gate's refusal (its
   permit map), or nil when the chain is exhausted or the budget spent."
  [:maybe
   [:or
    [:map [:content :string] [:model :string] [:latency-ms :int] [:attempts :int]]
    [:map [:skipped :map]]]])

(def MemoryPreview
  "A memory entry shaped for a prompt line."
  [:maybe
   [:map
    [:id {:optional true} :any]
    [:type {:optional true} :any]
    [:content {:optional true} :any]
    [:preview {:optional true} :any]
    [:P {:optional true} :any]]])

(def WrapHarvest
  "The harvested session data a wrap is synthesized from (the parts read
   outside `prompt-format`, whose shapes live in crystal.schema)."
  [:maybe
   [:map
    [:progress-notes {:optional true} AnyColl]
    [:completed-tasks {:optional true} AnyColl]
    [:git-commits {:optional true} AnyColl]
    [:hivemind-messages {:optional true} AnyColl]
    [:memory-ids-created {:optional true} AnyColl]
    [:memory-ids-accessed {:optional true} AnyColl]
    [:agent-id {:optional true} :any]
    [:project-id {:optional true} :any]]])

(def CatchupState
  "The loaded memories `synthesis/synthesize-catchup` briefs on."
  [:map
   [:axioms {:optional true} [:maybe [:sequential :map]]]
   [:decisions {:optional true} [:maybe [:sequential :map]]]
   [:conventions {:optional true} [:maybe [:sequential :map]]]
   [:sessions {:optional true} [:maybe [:sequential :map]]]
   [:expiring {:optional true} [:maybe [:sequential :map]]]])

(def CatchupResult
  [:maybe
   [:or
    [:map [:skipped [:= true]]]
    [:map [:synthesis :string] [:model :string] [:latency-ms :int] [:attempts :int]]]])

;; =============================================================================
;; claims
;; =============================================================================

(def Claims
  "Extracted claims: the claim maps the model returned, capped at 50, never nil."
  [:vector :map])

(def ClaimSetEntry
  "A claim-set memory entry, as `claims` reads it."
  [:maybe
   [:map
    [:id {:optional true} :any]
    [:tags {:optional true} [:maybe [:sequential :any]]]
    [:content {:optional true} :any]]])

(def ClaimsPipelineResult
  [:maybe
   [:map
    [:claims-count nat-int?]
    [:claim-set-id [:maybe :string]]
    [:supersedes-count nat-int?]
    [:supersedes-deferred :boolean]
    [:wrap-id-kind :any]]])

(def RewriteResult
  "`claims/rewrite-claim-set-parent!`: whether the re-anchor happened, and why
   not when it did not."
  [:map
   [:rewritten? :boolean]
   [:claim-set-id {:optional true} :any]
   [:old-wrap-id {:optional true} :any]
   [:new-wrap-id {:optional true} :any]
   [:supersedes-count {:optional true} nat-int?]
   [:reason {:optional true}
    [:maybe [:enum :exception :no-claim-set-id :no-new-wrap-id :no-op
             :already-canonical :tag-update-failed]]]])

(def SessionRewriteResult
  [:map
   [:session-id :any]
   [:new-wrap-id :any]
   [:scanned nat-int?]
   [:rewritten nat-int?]
   [:results [:vector RewriteResult]]
   [:error {:optional true} [:= :exception]]])

;; =============================================================================
;; hooks
;; =============================================================================

(def Scope
  "An edge scope: one project id or several."
  [:maybe [:or :string [:sequential :string]]])

(def WalkCursor
  "Where a bounded lifecycle walk resumes: [last-verified-millis eid] of the
   last index row it consumed; nil = the start of a pass."
  [:maybe [:tuple :int :int]])

(def WalkOpts
  "Per-call bounds of a lifecycle walk; absent keys come from config
   [:kg-lifecycle :budget]. :cursor overrides the saved resume point."
  [[:cursor {:optional true} WalkCursor]
   [:page-size {:optional true} pos-int?]
   [:max-rows {:optional true} pos-int?]
   [:max-ms {:optional true} pos-int?]])

(def WalkProgress
  "Progress keys every bounded lifecycle report carries: rows this call
   read, rows of the pass not yet read (nil when the index size is
   unknown), whether the pass ended, and where the next call resumes."
  [[:scanned nat-int?]
   [:remaining [:maybe nat-int?]]
   [:done? :boolean]
   [:cursor WalkCursor]])

(def PromotionOpts
  [:maybe
   (into [:map
          [:threshold {:optional true} number?]
          [:confidence {:optional true} number?]
          [:limit {:optional true} nat-int?]
          [:scope {:optional true} Scope]
          [:created-by {:optional true} [:maybe :string]]]
         WalkOpts)])

(def PromotionReport
  (into [:map [:promoted nat-int?] [:skipped nat-int?] [:below nat-int?]
         [:errors nat-int?] [:evaluated nat-int?]]
        WalkProgress))

(def Reinforcement
  "What the host announces under :kg.edges/reinforce when an edge gains
   confidence. Open: the host may add keys."
  [:map
   [:relation :keyword]
   [:confidence {:optional true} [:maybe number?]]
   [:previous-confidence {:optional true} [:maybe number?]]
   [:edge-id {:optional true} :any]
   [:from {:optional true} :any]
   [:to {:optional true} :any]
   [:scope {:optional true} :any]])

(def PromotionDecision
  [:maybe [:= :promote]])

(def AccessAnnouncement
  "What the host announces under :memory.entry/accessed when one entry is
   read. Open: the host may add keys."
  [:map
   [:id {:optional true} :any]
   [:tags {:optional true} [:maybe [:sequential :any]]]
   [:entry-project-id {:optional true} :any]
   [:accessing-project-id {:optional true} [:maybe :string]]
   [:directory {:optional true} [:maybe :string]]])

(def AccessRecord
  "A cross-project read that must be recorded as an xpoll tag."
  [:map
   [:id :any]
   [:tag :string]
   [:accessing-project-id :string]
   [:directory {:optional true} [:maybe :string]]])

(def AccessOutcome
  "What the read handler answers: nil when nothing is to be recorded."
  [:maybe [:enum :queued :dropped :pending]])

(def DecayPlanEntry
  "One entry of decay-plan: an action for a single edge."
  [:or
   [:map [:op [:= :fresh]] [:id :any]]
   [:map [:op [:= :decay]] [:id :any] [:confidence number?]]
   [:map [:op [:= :prune]] [:id :any]]])

(def DecayPlanEntries
  "The vector decay-plan returns."
  [:vector DecayPlanEntry])

(def DecayPlanOpts
  "Options passed to decay-plan."
  [:map
   [:staleness-days {:optional true} number?]
   [:limit {:optional true} nat-int?]])

(def DecayCycleOpts
  [:maybe
   (into [:map
          [:staleness-days {:optional true} number?]
          [:limit {:optional true} nat-int?]
          [:scope {:optional true} Scope]
          [:created-by {:optional true} [:maybe :string]]]
         WalkOpts)])

(def DecayReport
  (into [:map [:decayed nat-int?] [:pruned nat-int?] [:fresh nat-int?]
         [:errors nat-int?] [:evaluated nat-int?]]
        WalkProgress))

(def CycleOpts
  "Options of the memory cycles (cross-pollination, memory decay)."
  [:maybe
   [:map
    [:directory {:optional true} [:maybe :string]]
    [:limit {:optional true} [:maybe number?]]]])

(def ErrTrack
  "The failure track `hive-dsl.result/try-effect*` answers."
  [:map [:error :keyword]])

(def XpollResult
  [:or
   [:map [:ok [:map
               [:promoted nat-int?]
               [:candidates nat-int?]
               [:total-scanned nat-int?]
               [:error {:optional true} :string]
               [:entries {:optional true} [:vector :map]]]]]
   ErrTrack])

(def MemoryDecayResult
  [:or
   [:map [:ok [:map
               [:decayed nat-int?]
               [:expired nat-int?]
               [:total-scanned nat-int?]
               [:error [:maybe :string]]
               [:cleanup-error {:optional true} :any]]]]
   ErrTrack])

;; =============================================================================
;; tools
;; =============================================================================

(def EdgeBatch
  [:map [:created-count nat-int?] [:edge-ids [:vector :any]]])

(def CrystalEdgesIn
  [:map
   [:summary-id {:optional true} :any]
   [:harvested {:optional true}
    [:maybe
     [:map
      [:progress-notes {:optional true} [:maybe [:sequential :map]]]
      [:completed-tasks {:optional true} [:maybe [:sequential :map]]]
      [:memory-ids-created {:optional true} AnyColl]
      [:memory-ids-accessed {:optional true} AnyColl]]]]
   [:project-id {:optional true} :any]
   [:agent-id {:optional true} :any]])

(def CrystalEdges
  [:map
   [:derived-from [:maybe EdgeBatch]]
   [:co-accessed [:maybe EdgeBatch]]
   [:total-edges nat-int?]
   [:capped? :boolean]])