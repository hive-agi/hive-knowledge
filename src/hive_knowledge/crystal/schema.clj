(ns hive-knowledge.crystal.schema
  "Value objects of the crystal pure stratum: recall events, promotion scores,
   decay inputs and the shapes the wrap-prompt formatters read.

   Pure data. No I/O. The contracts in score, decay, scope, recall,
   recall-rules and prompt-format read these defs; the trifecta tests
   synthesize generators and mutants from them.")

(def RecallContext
  "Every recall context `score/recall-weights` weighs. The functions accept any
   keyword (an unknown context weighs 1.0); this is the closed vocabulary the
   tests generate from."
  [:enum :catchup-structural :wrap-structural :explicit-reference
   :cross-session :cross-project :user-feedback
   :behavioral-success :behavioral-failure :behavioral-correction])

(def DetectedContext
  "What `recall/detect-recall-context` returns."
  [:enum :user-feedback :explicit-reference :cross-project :cross-session
   :catchup-structural :wrap-structural])

(def QueryIntent
  "What `recall/classify-query-intent` returns."
  [:enum :catchup-structural :wrap-structural :explicit-reference])

(def Count
  "A non-negative event count. The true domain is unbounded; :gen/max only
   sizes the generated values, it does not restrict what validates."
  [:int {:min 0 :gen/max 1000}])

(def RecallEvent
  "One recall event, as `recall-rules` and `recall/aggregate-recalls` read it."
  [:map [:context :keyword]])

(def Recall
  "One counted recall as `score/calculate-promotion-score` reads it.
   A missing :count counts as 1. The body only multiplies, so any integer
   (negative included) is accepted: permissive in."
  [:map [:context :keyword] [:count {:optional true} :int]])

(def CountedRecall
  "One aggregated recall: a context and how many times it happened."
  [:map [:context :keyword] [:count :int]])

(def Contribution
  [:map [:context :keyword] [:weight :double] [:count :int] [:contribution :double]])

(def PromotionScore
  [:map [:score :double] [:breakdown [:vector Contribution]]])

(def Duration
  "A memory duration tier, spelled as a keyword or as the stored string."
  [:enum :ephemeral :short :short-term :medium :long :long-term :permanent
   "ephemeral" "short" "short-term" "medium" "long" "long-term" "permanent"])

(def NextDuration [:enum :short :medium :long :permanent])

(def DurationInput
  "What `score/current-duration->next` and `score/threshold-for-duration`
   accept: both run `(keyword duration)` and fall through to a default branch
   for anything unrecognised (nil included), so the input is any string or
   keyword. `Duration` above is the closed vocabulary the tests generate from."
  [:maybe [:or :string :keyword]])

(def Timestamp
  "What `decay/days-since` accepts: it runs `(str x)` on any non-blank value and
   returns nil when that does not parse as an ISO zoned date-time."
  [:maybe [:or :string :keyword :symbol :int :double :boolean]])

(def StringColl
  "A collection of strings read with `some`, `set` or `contains?`: a vector, a
   list, a lazy seq or a set all work, nil counts as empty."
  [:maybe [:or [:sequential :string] [:set :string]]])

(def DecayEntry
  "The part of a memory entry decay reads."
  [:map
   [:access-count {:optional true} [:maybe :int]]
   [:last-accessed {:optional true} [:maybe :string]]
   [:duration {:optional true} [:maybe [:or :string :keyword]]]
   [:type {:optional true} [:maybe [:or :string :keyword]]]])

(def DecayOpts
  [:map
   [:access-threshold {:optional true} :int]
   [:recency-days {:optional true} :int]])

(def TaggedEntry
  "A memory entry as `scope` reads it: only its tags."
  [:map [:tags {:optional true} [:maybe [:sequential :string]]]])

(def KgEdge
  [:map
   [:kg-edge/from {:optional true} :any]
   [:kg-edge/relation {:optional true} :any]
   [:kg-edge/to {:optional true} :any]
   [:kg-edge/confidence {:optional true} [:maybe number?]]])

(def KgEdgesCreated
  [:map
   [:edges {:optional true} [:maybe [:sequential KgEdge]]]
   [:by-relation {:optional true} [:maybe [:map-of :keyword :any]]]])

(def KanbanMovement
  [:map
   [:kanban-movement/title {:optional true} :any]
   [:kanban-movement/from {:optional true} :any]
   [:kanban-movement/to {:optional true} :any]
   [:kanban-movement/at {:optional true} :any]])

(def KanbanMovements
  [:map [:movements {:optional true} [:maybe [:sequential KanbanMovement]]]])

(def StatsHeaderInput
  [:map
   [:duration {:optional true} :any]
   [:created-count {:optional true} :any]
   [:accessed-count {:optional true} :any]
   [:recall-count {:optional true} :any]
   [:shout-count {:optional true} :any]
   [:kg-edge-count {:optional true} :any]
   [:kanban-mvs-count {:optional true} :any]])

(def Shout
  "A hivemind shout in either shape: the full one `hivemind/shout!` emits
   (:agent-id :event-type :message :task :project-id) or the abbreviated one
   `piggyback/fetch-history` returns (:a :e :m :t :p)."
  [:map
   [:agent-id {:optional true} [:maybe :string]]
   [:a {:optional true} [:maybe :string]]
   [:event-type {:optional true} [:maybe [:or :string :keyword]]]
   [:e {:optional true} [:maybe [:or :string :keyword]]]
   [:message {:optional true} [:maybe :string]]
   [:m {:optional true} [:maybe :string]]
   [:task {:optional true} [:maybe :string]]
   [:t {:optional true} [:maybe :string]]
   [:project-id {:optional true} [:maybe :string]]
   [:p {:optional true} [:maybe :string]]])

(def Shouts [:maybe [:sequential Shout]])
