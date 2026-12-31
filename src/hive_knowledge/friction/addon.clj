;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.friction.addon
  "Addon glue for tool-friction: what the hive sees of it.

     memory command=friction          record one report (or a sighting of one)
     memory command=friction-resolve  close an open report in place
     memory command=friction-list     the worst open frictions
     catchup block :tool-friction     the top five, every session

   Installed by a hive-knowledge post-init hook, so it lives and dies with the
   hive.knowledge addon. Every host touch is soft (host.* bridges, the
   hive-addon command registry): with no host it installs nothing and fails
   nothing. Idempotent: a reload re-registers over the previous install."
  (:require [clojure.string :as str]
            [hive-addon.registry.commands :as addon-cmds]
            [hive-knowledge.friction.core :as fc]
            [hive-knowledge.friction.schema :as fsch]
            [hive-knowledge.friction.store :as fs]
            [hive-knowledge.host.memory-types :as host-types]
            [taoensso.timbre :as log]
            [hive-knowledge.friction.hypothesis :as hyp]
            [hive-knowledge.friction.hypothesizer :as hz]
            [hive-spi.catchup.registry :as catchup-registry]
            [malli.core :as m]))

(def contributor
  "The addon key the commands are contributed under. hive.knowledge's
   shutdown retracts everything under it."
  :hive-knowledge)

;; =============================================================================
;; Translation (pure)
;; =============================================================================

(defn- kw [s] (when-not (str/blank? (some-> s name)) (keyword (str/lower-case (name s)))))

(defn- text [s] (when-not (str/blank? (some-> s str)) (str/trim (str s))))

(defn params->report
  "The FrictionReport an MCP call's PARAMS describe. The canonical names avoid
   the memory tool's own (`command`, `source`, `model`), hence target_tool,
   target_command, origin, agent_model. The names callers reach for first are
   accepted as aliases: tool (= target_tool), target_cmd / sub_command
   (= target_command), content / message (= observed). `command` itself is
   never read: it is the memory tool's dispatch key."
  [{:keys [target_tool tool target_command target_cmd sub_command kind cost observed
           content message expected workaround repro origin agent_id agent_kind
           agent_model owner tags]}]
  (let [tags*     (->> (if (string? tags) (str/split tags #",") tags)
                       (keep text)
                       distinct
                       vec)
        tool*     (or (text target_tool) (text tool))
        command*  (or (text target_command) (text target_cmd) (text sub_command))
        observed* (or (text observed) (text content) (text message))]
    (cond-> {:tool     tool*
             :kind     (kw kind)
             :cost     (or (kw cost) :papercut)
             :observed observed*
             :origin   (or (kw origin) :explicit)}
      command*              (assoc :command command*)
      (text expected)       (assoc :expected (text expected))
      (text workaround)     (assoc :workaround (text workaround))
      (text repro)          (assoc :repro (text repro))
      (text agent_id)       (assoc :agent-id (text agent_id))
      (kw agent_kind)       (assoc :agent-kind (kw agent_kind))
      (text agent_model)    (assoc :model (text agent_model))
      (text owner)          (assoc :owner (text owner))
      (seq tags*)           (assoc :tags tags*))))

(defn- reply [v] {:type "text" :text (pr-str v)})

;; =============================================================================
;; Handlers
;; =============================================================================

(def report-field->param
  "Which call param fills each FrictionReport field, so an invalid report is
   explained in the names the caller sends, never the internal field names."
  {:tool "target_tool (alias tool)" :command "target_command" :kind "kind"
   :cost "cost" :observed "observed (alias content)" :expected "expected"
   :workaround "workaround" :repro "repro" :origin "origin"
   :agent-id "agent_id" :agent-kind "agent_kind" :model "agent_model" :owner "owner"
   :tags "tags"})

(def example-call
  "memory command=friction target_tool=git target_command=commit kind=unclear-error cost=detour observed=\"commit refused with no reason\" workaround=\"retried with all=true\"")

(def enum-params
  "Every enum call param with its allowed values, read off the friction
   schema so the reply and the validator never disagree."
  (into {}
        (map (fn [[param schema]] [param (mapv name (m/children schema))]))
        [["kind" fsch/Kind] ["cost" fsch/Cost]
         ["agent_kind" fsch/AgentKind] ["origin" fsch/Origin]]))

(defn invalid-reply
  "The {:status :invalid} answer for ERRORS (humanized, keyed by report
   field; the validator reports every invalid field in one pass), naming the
   params to send, the accepted values of EVERY enum param (:enums, an earlier bug report: cost and agent_kind were named only in the
   error), and an example call."
  [errors]
  {:status   :invalid
   :errors   (into {} (map (fn [[k v]] [(get report-field->param k (name k)) v])) errors)
   :required ["target_tool (alias tool)" "kind" "observed (alias content)"]
   :accepted (vec (sort (vals report-field->param)))
   :kinds    (get enum-params "kind")
   :enums    enum-params
   :example  example-call})

(defn handle-friction
  "Record one friction report."
  [params]
  (if-let [store (fs/active-store)]
    (let [r (fs/record! store (params->report params))]
      (reply (if (= :invalid (:status r)) (invalid-reply (:errors r)) r)))
    (reply {:status :no-store})))

(defn- invalid-resolution-reply
  "Explain invalid resolve inputs in MCP parameter names, like invalid-reply."
  [errors]
  {:status :invalid
   :errors (into {} (map (fn [[k v]] [(name k) v])) errors)
   :required ["id" "resolution" "ref + branch when resolution=fixed"]
   :accepted ["fixed" "wontfix" "duplicate" "stale" "not-reproducible"]
   :example "memory command=friction-resolve id=<id> resolution=fixed ref=<commit or PR> branch=<staging|main>"})

(defn handle-friction-resolve
  "Close one open friction with a closed-set resolution; keep its memory ID.
   resolution=fixed needs ref (commit/PR) and branch (where the fix lives)."
  [{:keys [id resolution ref branch note duplicate_of]}]
  (let [id (text id)
        resolution (when (or (string? resolution) (keyword? resolution)) (kw resolution))
        opts {:resolution resolution
              :ref (when (some? ref) (str/trim (str ref)))
              :branch (when (some? branch) (str/trim (str branch)))
              :note (when (some? note) (str/trim (str note)))
              :duplicate-of (when (some? duplicate_of) (str/trim (str duplicate_of)))}]
    (reply
     (if-not id
       (invalid-resolution-reply {:id ["required"]})
       (if-let [store (fs/active-store)]
         (let [result (fs/resolve! store id opts)]
           (if (= :invalid (:status result))
             (invalid-resolution-reply (:errors result))
             result))
         {:status :no-store})))))

(defn handle-friction-list
  "The worst open frictions, one line each. A failed store read answers
   {:status :store-unavailable ..}, never {:count 0}."
  [{:keys [limit]}]
  (let [r (fs/list-open (fs/active-store) (or (some-> limit long) 10))]
    (reply (if (= :ok (:status r))
             {:count (count (:rows r))
              :frictions (mapv fc/summary-line (:rows r))}
             r))))

(def ^:private hypothesis-state
  "When generation last ran, whether it is running, and the evidence keys
   asked this process that yielded nothing (not re-asked until restart)."
  (atom {:running? false :last-ms 0 :empty-keys #{}}))

(def auto-interval-ms
  "Least time between two background generations triggered by catchup."
  (* 6 60 60 1000))

(defn run-hypothesize!
  "Generate hypotheses for up to MAX-GROUPS unhypothesized evidence groups
   with the configured hypothesizer ([:friction :hypothesizer], default the
   synthesis model). Single-flight: a second call while one runs answers
   {:status :already-running}. OPTS {:store :hypothesizer} override the
   active store and the configured model (the ports a test hands in).
   The answer names the :model and :provider asked; :status is :degraded
   when groups were asked and every one came back empty or errored."
  ([max-groups] (run-hypothesize! max-groups nil))
  ([max-groups opts]
   (let [[old _] (swap-vals! hypothesis-state assoc :running? true)]
     (if (:running? old)
       {:status :already-running}
       (try
         (let [store (or (:store opts) (fs/active-store))
               hz    (when store (or (:hypothesizer opts) (hz/configured)))]
           (cond
             (nil? store) {:status :no-store}
             (nil? hz)    {:status :no-model}
             :else
             (let [r (fs/hypothesize! store hz max-groups (:empty-keys old))]
               (swap! hypothesis-state update :empty-keys into (:empty r))
               (merge r (hz/identity-of hz)
                      {:status (if (and (seq (:asked r)) (empty? (:written r)))
                                 :degraded
                                 :ok)}))))
         (catch Throwable t
           (log/warn t "tool-friction: hypothesis generation failed")
           {:status :error :error (ex-message t)})
         (finally
           (swap! hypothesis-state assoc :running? false
                  :last-ms (System/currentTimeMillis))))))))

(defn- maybe-trigger!
  "Start a background generation when the last one is older than
   auto-interval-ms. Never blocks the caller."
  []
  (let [{:keys [running? last-ms]} @hypothesis-state]
    (when (and (not running?)
               (> (- (System/currentTimeMillis) last-ms) auto-interval-ms))
      (future (run-hypothesize! 3))
      true)))

(defn handle-friction-hypothesize
  "Generate hypotheses now, synchronously."
  [{:keys [limit]}]
  (reply (run-hypothesize! (or (some-> limit long) 3))))

(defn review-preview
  "Pending hypotheses as one line each: title, tool, id."
  [entries]
  (mapv (fn [e] (str (hyp/title-of e) " ("
                     (some #(when (clojure.string/starts-with? % "tool:") (subs % 5)) (map str (:tags e)))
                     ") " (:id e)))
        entries))

(defn handle-friction-review
  "Hypotheses awaiting review. Resolve one with memory review id=..
   verdict=approve|reject (reject: as=note)."
  [{:keys [limit]}]
  (let [rows (fs/pending-hypotheses (or (some-> limit long) 25))]
    (reply {:pending (count rows)
            :hypotheses (review-preview rows)
            :resolve "memory review id=<id> verdict=approve | verdict=reject as=note; memory get id=<id> for the full hypothesis"})))

(def commands
  {"friction"
   {:handler handle-friction
    :description (str "Report tool friction: a tool that blocked, misled or slowed you (or, kind=praise, one that got it exactly right). "
                      "Repeat reports of the same friction add a sighting instead of a duplicate. "
                      "Required: target_tool, kind, observed. Example: " example-call)
    :params {"target_tool"    {:type "string" :description "[friction] REQUIRED. Tool that caused it, e.g. mcp__hive__code or memory (alias: tool, except through multi where tool is the router key)"}
             "tool"           {:type "string" :description "[friction] Alias of target_tool"}
             "target_command" {:type "string" :description "[friction] Its sub-command, e.g. 'carto multi'"}
             "kind"           {:type "string" :enum ["bug" "wrong-doc" "missing-capability" "unclear-error" "param-shape" "slow" "discoverability" "praise"] :description "[friction] REQUIRED. What kind of friction"}
             "cost"           {:type "string" :enum ["blocked" "detour" "papercut" "none"] :description "[friction] What it cost you (default papercut)"}
             "observed"       {:type "string" :description "[friction] REQUIRED. What happened: the shortest decisive line, never a log dump (alias: content)"}
             "expected"       {:type "string" :description "[friction] What you expected instead"}
             "workaround"     {:type "string" :description "[friction] How you got past it; shown to the next agent"}
             "repro"          {:type "string" :description "[friction] The args you sent, secrets removed"}
             "origin"         {:type "string" :enum ["explicit" "retro" "auto"] :description "[friction] Intake path (default explicit)"}
             "agent_kind"     {:type "string" :enum ["ling" "swarm" "hivemind" "coordinator" "human"] :description "[friction] What kind of agent is reporting"}
             "agent_model"    {:type "string" :description "[friction] Model of the reporting agent"}
             "owner"          {:type "string" :description "[friction] Repo that owns the fix, when the tool table does not know"}
             "tags"           {:type "array" :items {:type "string"} :description "[friction] Labels stored with the report, e.g. a run ledger (array or comma-separated). Not part of its identity; a repeat sighting adds new ones. friction-*, tool:, tool-cmd:, scope:, agent: tags are reserved and dropped"}}}
   "friction-resolve"
   {:handler handle-friction-resolve
    :description "Close an open tool-friction in place. Required: id and resolution; fixed also requires ref and branch (where the fix lives); duplicate also requires duplicate_of."
    :params {"id" {:type "string" :description "[friction-resolve] REQUIRED. Existing tool-friction memory entry ID"}
             "resolution" {:type "string" :enum ["fixed" "wontfix" "duplicate" "stale" "not-reproducible"] :description "[friction-resolve] REQUIRED. Reason for closing"}
             "ref" {:type "string" :description "[friction-resolve] Fixing commit, PR or card; REQUIRED if resolution=fixed"}
             "branch" {:type "string" :description "[friction-resolve] Branch the fix is on (e.g. staging, main); REQUIRED if resolution=fixed, so a staging-only fix is recorded as staging-only"}
             "note" {:type "string" :description "[friction-resolve] Optional explanation"}
             "duplicate_of" {:type "string" :description "[friction-resolve] REQUIRED if resolution=duplicate; target entry or card ID"}}}
   "friction-list"
   {:handler handle-friction-list
    :description "The worst open tool frictions, worst first."
    :params {}}
   "friction-hypothesize"
   {:handler handle-friction-hypothesize
    :description "Ask the configured hypothesizer ([:friction :hypothesizer], default the synthesis model) for experiment-ready hypotheses over open tool frictions, one evidence group per tool+sub-command; each is parked for review, text variants tagged lab-ready, code variants routed to kanban. Catchup also triggers this in the background at most every 6h."
    :params {}}
   "friction-review"
   {:handler handle-friction-review
    :description "Tool-friction hypotheses awaiting review. Resolve with memory review id=<id> verdict=approve | verdict=reject as=note."
    :params {}}})

;; =============================================================================
;; Catchup block
;; =============================================================================

(def block-cache-policy
  "The host block-cache policy (hive-mcp.tools.catchup.block-cache) the
   :tool-friction block opts into.

   The value is the same for every caller on a project, so it is keyed by
   project alone. Any memory write carrying a friction report's type tag, the
   hypothesis family tag or the review queue tag drops it at once, so a fresh
   report or a resolved review shows on the next catchup. A write that misses
   those tags (a review that strips them) is bounded by the TTL.

   Plain data under :block/cache: a host older than the block cache ignores
   the key, and its registry schema is an open map, so nothing breaks there."
  {:key-by     [:project-id]
   :fresh-ms   (* 60 1000)
   :max-age-ms (* 10 60 1000)
   :drop-tags  #{fc/entry-type hyp/family-tag hyp/queue-tag hyp/candidate-type}})

(def block
  "Every catchup: the worst open frictions, and the hypotheses waiting for a
   human. Also nudges a background generation when the last one is stale.
   Served through the host's shared block cache (`block-cache-policy`).
   :pending is the queue's size (`fs/pending-count`), not the preview page;
   :pending-at-least? marks a floor from a store that cannot count."
  {:block/id    :tool-friction
   :block/order 45
   :block/cache block-cache-policy
   :block/fn    (fn [_ctx]
                  (let [rows    (fs/top-open 5)
                        pending (fs/pending-hypotheses 3)
                        queued  (fs/pending-count)
                        started (maybe-trigger!)]
                    (cond-> {:open (mapv fc/summary-line rows)
                             :review (cond-> {:pending (:count queued)
                                              :preview (review-preview (take 3 pending))}
                                       (:at-least? queued) (assoc :pending-at-least? true))
                             :hint (str "Worst open tool frictions + model-generated hypotheses awaiting your review. "
                                        "memory command=friction-review lists them; memory get id=<id> reads one; "
                                        "memory review id=<id> verdict=approve | verdict=reject as=note resolves a hypothesis. "
                                        "Close a report: memory command=friction-resolve id=<id> resolution=fixed. "
                                        "Report friction: memory command=friction (repeat = +1 sighting).")}
                      started (assoc :generating true))))})

;; =============================================================================
;; Install
;; =============================================================================

(def memory-types
  "Types this addon owns. friction-hypothesis is write-gated the way axioms
   are: a write parks as friction-hypothesis-candidate until a human resolves
   it with `memory review`."
  {:tool-friction
   {:description "A tool-friction report: one tool getting in an agent's way, or (praise) doing exactly right."
    :abstraction 2 :duration :medium :mcp? true :catchup nil}
   :friction-hypothesis
   {:description "An accepted hypothesis about why a tool causes friction and what change fixes it."
    :abstraction 3 :duration :long :mcp? true :catchup nil
    :gate {:queue-as :friction-hypothesis-candidate
           :queue-tag "hypothesis-pending"
           :reason "`:friction-hypothesis` is human-reviewed. The entry was parked as :friction-hypothesis-candidate and is previewed in the next catchup's :tool-friction block. `memory review` accepts or rejects it."}}
   :friction-hypothesis-candidate
   {:description "A model- or agent-proposed tool-friction hypothesis awaiting human review."
    :abstraction 3 :duration :long :mcp? false :catchup nil}})

(defn install-block!
  "Register the :tool-friction block in `hive-spi.catchup.registry`, the
   registry the host composes catchup from. Returns the block id."
  []
  (catchup-registry/register-block! block)
  (:block/id block))

(defn install!
  "Register the memory types, the memory commands and the catchup block.
   Returns what was installed. The types go through `host-types/register!`,
   whose writer persists to the host config; bind `host-types/*writer*` to
   aim it elsewhere (tests do)."
  []
  (doseq [[k v] memory-types] (host-types/register! k v))
  (addon-cmds/contribute! "memory" contributor commands)
  (install-block!)
  (log/info "tool-friction: installed memory types, commands + catchup block")
  {:types (vec (keys memory-types)) :commands (vec (keys commands)) :block (:block/id block)})

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private Param
  "One MCP call param value as the host hands it over."
  [:maybe [:or [:string {:gen/elements ["git" " Bug " "" "unclear-error" "detour" "a1" "ling"]}]
           :keyword]])

(def FrictionParams
  "The params of memory command=friction (snake_case, as sent)."
  [:map
   [:target_tool {:optional true} Param] [:tool {:optional true} Param]
   [:target_command {:optional true} Param] [:target_cmd {:optional true} Param]
   [:sub_command {:optional true} Param] [:kind {:optional true} Param]
   [:cost {:optional true} Param] [:observed {:optional true} Param]
   [:content {:optional true} Param] [:message {:optional true} Param]
   [:expected {:optional true} Param] [:workaround {:optional true} Param]
   [:repro {:optional true} Param] [:origin {:optional true} Param]
   [:agent_id {:optional true} Param] [:agent_kind {:optional true} Param]
   [:agent_model {:optional true} Param] [:owner {:optional true} Param]
   [:tags {:optional true} [:maybe [:or :string [:sequential {:gen/max 3} Param]]]]])

(def ^:private ReportDraft
  "params->report's answer: a FrictionReport candidate, validated downstream
   by record!. :cost and :origin always carry a default."
  [:map
   [:tool [:maybe :string]] [:kind [:maybe :keyword]] [:cost :keyword]
   [:observed [:maybe :string]] [:origin :keyword]])

(def ^:private TextReply [:map [:type [:= "text"]] [:text :string]])

(def ^:private LimitParams [:map [:limit {:optional true} [:maybe nat-int?]]])

(def ^:private ResolveParams
  [:map [:id {:optional true} Param] [:resolution {:optional true} Param]
   [:ref {:optional true} Param] [:note {:optional true} Param]
   [:duplicate_of {:optional true} Param]])

(def ^:private InvalidReply
  [:map [:status [:= :invalid]] [:errors [:map-of :string :any]]
   [:required [:vector :string]] [:accepted [:vector :string]]
   [:kinds [:vector :string]] [:enums [:map-of :string [:vector :string]]]
   [:example :string]])

(def ^:private RunResult
  [:map [:status [:enum :ok :degraded :already-running :no-store :no-model :error]]])

(def ^:private RunOpts
  "The ports run-hypothesize! takes instead of the active store and model."
  [:maybe [:map [:store {:optional true} [:maybe fs/MemoryStore]]
           [:hypothesizer {:optional true} [:maybe hz/Hypothesizer]]]])

(def ^:private HypEntry
  [:map [:id {:optional true} [:maybe :string]] [:content {:optional true} [:maybe :string]]
   [:tags {:optional true} [:maybe [:sequential :string]]]])

(m/=> params->report [:=> [:cat FrictionParams] ReportDraft])
(m/=> invalid-reply [:=> [:cat [:map-of :keyword [:sequential :string]]] InvalidReply])
(m/=> handle-friction [:=> [:cat FrictionParams] TextReply])
(m/=> handle-friction-resolve [:=> [:cat ResolveParams] TextReply])
(m/=> handle-friction-list [:=> [:cat LimitParams] TextReply])
(m/=> run-hypothesize! [:function
                        [:=> [:cat nat-int?] RunResult]
                        [:=> [:cat nat-int? RunOpts] RunResult]])
(m/=> handle-friction-hypothesize [:=> [:cat LimitParams] TextReply])
(m/=> review-preview [:=> [:cat [:sequential HypEntry]] [:vector :string]])
(m/=> handle-friction-review [:=> [:cat LimitParams] TextReply])
(m/=> install-block! [:=> [:cat] [:= :tool-friction]])
(m/=> install! [:=> [:cat] [:map [:types [:vector :keyword]] [:commands [:vector :string]]
                            [:block [:= :tool-friction]]]])
