;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.findings.addon
  "Addon glue for findings: what the hive sees of it.

     memory command=finding          report one failed/blocking check (or a
                                     sighting of one); the first sighting
                                     opens ONE kanban card
     memory command=finding-resolve  close an open finding in place
     memory command=finding-list     open findings, most sighted first

   Registered the way hive-knowledge.friction.addon registers its verbs
   (`addon-cmds/contribute!` under the :hive-knowledge contributor), and
   installed by a hive-knowledge post-init hook. Idempotent."
  (:require [clojure.string :as str]
            [hive-addon.registry.commands :as addon-cmds]
            [hive-knowledge.findings.core :as fc]
            [hive-knowledge.findings.store :as fs]
            [hive-knowledge.host.memory-types :as host-types]
            [taoensso.timbre :as log]))

(def contributor
  "The addon key the commands are contributed under. hive.knowledge's
   shutdown retracts everything under it."
  :hive-knowledge)

(def ^:dynamic *card-sink*
  "Overrides the live card sink (tests bind a stub)."
  nil)

(defn- card-sink [] (or *card-sink* (fs/spi-card-sink)))

;; =============================================================================
;; Translation (pure)
;; =============================================================================

(defn- text [s] (when-not (str/blank? (some-> s str)) (str/trim (str s))))

(defn- kw [s] (some-> (text s) str/lower-case (str/replace #"^:" "") keyword))

(defn- listed [v]
  (cond (string? v) (vec (keep text (str/split v #",")))
        (sequential? v) (vec v)))

(defn- artifact [a]
  (if (map? a)
    (cond-> {:path (text (or (:path a) (get a "path")))}
      (text (or (:sha256 a) (get a "sha256"))) (assoc :sha256 (text (or (:sha256 a) (get a "sha256"))))
      (kw (or (:kind a) (get a "kind")))       (assoc :kind (kw (or (:kind a) (get a "kind")))))
    {:path (text a)}))

(defn- ->replay [r]
  (when (map? r)
    (let [g #(or (get r %) (get r (name %)))]
      (cond-> {:store (some-> (g :store) str) :run (some-> (g :run) str)
               :pin (let [p (g :pin)] (if (map? p) p {}))}))))

(defn params->finding
  "The TestFinding an MCP call's PARAMS describe. The canonical names avoid
   the memory tool's own (`command`, `source`, `kind`): finding_source,
   finding_kind. `detected_at`, `run`, `service`, `subject`, `layer`,
   `reason`, `check_id`, `evidence_ids`, `artifacts`, `replay`, `card`."
  [{:keys [finding_source finding_kind detected_at run service subject layer
           reason check_id evidence_ids artifacts replay card]}]
  (let [arts (some->> artifacts (map artifact) vec)]
    (cond-> {:finding/source      (kw finding_source)
             :finding/kind        (kw finding_kind)
             :finding/detected-at (kw detected_at)
             :finding/run         (text run)
             :finding/service     (text service)
             :finding/subject     (if (string? subject) (text subject) subject)}
      (kw layer)            (assoc :finding/layer (kw layer))
      (kw reason)           (assoc :finding/reason (kw reason))
      (some? check_id)      (assoc :finding/check-id check_id)
      (some? evidence_ids)  (assoc :finding/evidence-ids (vec evidence_ids))
      arts                  (assoc :finding/artifacts arts)
      (map? replay)         (assoc :finding/replay (->replay replay))
      (text card)           (assoc :finding/card (text card)))))

(defn- reply [v] {:type "text" :text (pr-str v)})

(declare commands example-call)

(defn- help-call?
  "Is PARAMS a `help` call rather than a real one?

   The host's generic help never reaches these verbs: their root is opaque
   (addon-contributed), so `trailing-help` hands the call straight to the
   handler, which then runs the verb against an empty params map (review round
   4, L4: `finding-list help` listed the findings instead of explaining
   itself). Deciding here keeps the fix inside the addon that owns the verbs,
   and costs the host nothing.

   The command token arrives exactly as the caller spelled it, so the test is
   on its LAST word: `finding help`, `finding-list help` and a bare `help` all
   answer help, matched case-insensitively after a trim."
  [params]
  (let [c (some-> (:command params) str str/trim str/lower-case)]
    (or (= "help" c) (str/ends-with? (or c "") " help"))))

(defn- help-reply
  "The help answer for VERB: its description, its params and an example call,
   in the host's own shape (a text body)."
  [verb]
  (let [spec (get commands verb)]
    {:type "text"
     :text (str "'memory command=" verb "': " (:description spec)
                "\n\nParams:\n"
                (str/join "\n" (for [[k v] (sort-by key (:params spec))]
                                 (str "  - " k " (" (:type v) ")"
                                      (when (:enum v)
                                        (str "; one of " (str/join ", " (:enum v))))
                                      (when (:description v) (str " -- " (:description v))))))
                "\n\nExample: " (or (:example spec) example-call))}))

;; =============================================================================
;; Handlers
;; =============================================================================

(def example-call
  "memory command=finding finding_source=hive-test finding_kind=failed detected_at=e2e run=run-1 service=billing subject=billing.handlers/charge layer=http reason=status-mismatch")

(def finding-field->param
  {:finding/source "finding_source" :finding/kind "finding_kind"
   :finding/detected-at "detected_at" :finding/run "run" :finding/service "service"
   :finding/subject "subject" :finding/layer "layer" :finding/reason "reason"
   :finding/check-id "check_id" :finding/evidence-ids "evidence_ids"
   :finding/artifacts "artifacts" :finding/replay "replay" :finding/card "card"})

(defn invalid-reply
  "The {:status :invalid} answer for ERRORS, keyed by the call params."
  [errors]
  {:status   :invalid
   :errors   (into {} (map (fn [[k v]] [(get finding-field->param k (str k)) v])) errors)
   :required ["finding_source" "finding_kind" "detected_at" "run" "service" "subject"]
   :accepted (vec (sort (vals finding-field->param)))
   :kinds    (mapv name fc/kinds)
   :note     "only failed and blocking open a finding; incomplete, unproven and stale never do"
   :example  example-call})

(defn handle-finding
  "Report one finding. The store's answer is passed through, so a caller
   meets these limits:
   - {:status :busy}: another report of the same fingerprint (or of its lock
     stripe) held the lock past the wait bound; nothing was written, retry
     later.
   - :card-opening? true: another caller is opening this finding's card right
     now; this report counted the sighting and opened no card.
   - a subject (or service, layer, reason) outside the canonical form hf1 is
     refused with :error :findings/not-canonical: a subject is a string or a
     vector of strings, keywords and integers (no map, set, float, boolean,
     symbol; depth at most 4, at most 32 elements)."
  [params]
  (if (help-call? params)
    (help-reply "finding")
    (if-let [store (fs/active-store)]
      (let [finding (params->finding params)
            r (fs/record! store (card-sink) finding
                          (cond-> (select-keys params [:directory])
                            (text (:owner params)) (assoc :project-id (text (:owner params)))))
            canon (fc/canonical-result finding)]
        (reply (if (= :invalid (:status r))
                 (cond-> (invalid-reply (:errors r))
                   (:error canon) (assoc :error (:error canon)
                                         :field (get finding-field->param
                                                     (keyword "finding" (name (:field canon))))))
                 r)))
      (reply {:status :no-store}))))

(defn- invalid-resolution-reply [errors]
  {:status   :invalid
   :errors   (into {} (map (fn [[k v]] [(name k) v])) errors)
   :required ["id" "resolution" "introduced_at + prevented_by + ref + branch when resolution=fixed"]
   :accepted {:resolution (mapv name fc/resolutions)
              :introduced_at (mapv name fc/introduced-at-layers)
              :prevented_by "the id of the law, guard, type, flow label or test that makes the defect impossible, or none with a reason"
              :ref "the fixing commit sha or pull request"
              :branch "the branch the fix is on, e.g. staging or main"}
   :example  "memory command=finding-resolve id=<id> resolution=fixed introduced_at=code prevented_by=law/charge-positive ref=<commit or PR> branch=<staging|main>"})

(defn handle-finding-resolve
  "Close one open finding. resolution=fixed needs introduced_at,
   prevented_by (a declaration id, or none with reason), ref (the fixing
   commit or PR) and branch (where that commit lives). {:status :busy}
   means a report of the same finding held the lock past the wait bound:
   nothing was written, retry later."
  [{:keys [id resolution introduced_at prevented_by reason ref branch duplicate_of]
    :as params}]
  (let [id (when-not (help-call? params) (text id))
        pb (text prevented_by)
        req {:resolution    (kw resolution)
             :introduced-at (kw introduced_at)
             :prevented-by  (cond (nil? pb) nil
                                  (= "none" (str/lower-case pb)) :none
                                  :else pb)
             :reason        (text reason)
             :ref           (text ref)
             :branch        (text branch)
             :duplicate-of  (text duplicate_of)}]
    (reply
     (cond
       (help-call? params) (help-reply "finding-resolve")
       (not id) (invalid-resolution-reply {:id ["required"]})
       :else
       (if-let [store (fs/active-store)]
         (let [r (fs/resolve! store id req)]
           (if (= :invalid (:status r)) (invalid-resolution-reply (:errors r)) r))
         {:status :no-store})))))

(defn handle-finding-list
  "Open findings, most sighted first, with the count per
   [introduced-at detected-at] pair. A failed store read answers
   {:status :store-unavailable ..}, never {:count 0}."
  [{:keys [limit run finding_source] :as params}]
  (if (help-call? params)
    (help-reply "finding-list")
    (let [r (fs/list-open (fs/active-store) (or (some-> limit long) 10)
                          {:run (text run) :source (kw finding_source)})]
      (reply (if (= :ok (:status r))
               {:count    (count (:rows r))
                :findings (mapv fc/summary-line (:rows r))
                :pairs    (:pairs r)}
               r)))))

(def commands
  {"finding"
   {:handler handle-finding
    :description (str "Report a failed or blocking check as a finding. Repeat reports of the same defect (service, subject, layer, reason) add a sighting instead of a duplicate; the first one opens one kanban card. "
                      "Required: finding_source, finding_kind, detected_at, run, service, subject.")
    :example example-call
    :params {"finding_source" {:type "string" :enum (mapv name fc/sources) :description "[finding] REQUIRED. Producer"}
             "finding_kind"   {:type "string" :enum (mapv name fc/kinds) :description "[finding] REQUIRED. failed or blocking; never incomplete"}
             "detected_at"    {:type "string" :enum (mapv name fc/detected-at-layers) :description "[finding] REQUIRED. Where it was caught"}
             "run"            {:type "string" :description "[finding] REQUIRED. Run id (sighting data, not identity)"}
             "service"        {:type "string" :description "[finding] REQUIRED. Service under test"}
             "subject"        {:type "string" :description "[finding] REQUIRED. Operation, handler name or bundle subject"}
             "layer"          {:type "string" :description "[finding] Layer of the check, e.g. http"}
             "reason"         {:type "string" :description "[finding] Reason keyword from a closed set, e.g. status-mismatch"}
             "check_id"       {:type "string" :description "[finding] Producer's check id"}
             "evidence_ids"   {:type "array" :items {:type "string"} :description "[finding] Evidence ids behind it"}
             "artifacts"      {:type "array" :items {:type "object"} :description "[finding] [{path sha256 kind}]"}
             "replay"         {:type "object" :description "[finding] {store run pin}: how to replay the run"}
             "card"           {:type "string" :description "[finding] The run's intent card"}
             "owner"          {:type "string" :description "[finding] Project the entry is scoped to (default: the service)"}}}
   "finding-resolve"
   {:handler handle-finding-resolve
    :description "Close an open finding in place. fixed REQUIRES introduced_at (requirement, specification, design, module-spec, code, adapter) and prevented_by (the declaration that now makes the defect impossible, or none with a reason), ref (the fixing commit sha or PR) and branch (the branch it is on: a fix on a branch the server does not load is not live)."
    :example "memory command=finding-resolve id=<id> resolution=fixed introduced_at=code prevented_by=law/charge-positive ref=<commit or PR> branch=<staging|main>"
    :params {"id"            {:type "string" :description "[finding-resolve] REQUIRED. Finding memory entry ID"}
             "resolution"    {:type "string" :enum (mapv name fc/resolutions) :description "[finding-resolve] REQUIRED"}
             "introduced_at" {:type "string" :enum (mapv name fc/introduced-at-layers) :description "[finding-resolve] REQUIRED if fixed"}
             "prevented_by"  {:type "string" :description "[finding-resolve] REQUIRED if fixed: declaration id, or none"}
             "reason"        {:type "string" :description "[finding-resolve] Required when prevented_by=none"}
             "ref"           {:type "string" :description "[finding-resolve] REQUIRED if fixed: fixing commit sha or PR"}
             "branch"        {:type "string" :description "[finding-resolve] REQUIRED if fixed: branch the fix is on, e.g. staging or main"}
             "duplicate_of"  {:type "string" :description "[finding-resolve] REQUIRED if duplicate"}}}
   "finding-list"
   {:handler handle-finding-list
    :description "Open findings, most sighted first, plus the count per (introduced-at, detected-at) pair."
    :example "memory command=finding-list limit=10"
    :params {"limit"          {:type "integer" :description "[finding-list] Rows (default 10)"}
             "run"            {:type "string" :description "[finding-list] Only findings sighted in this run"}
             "finding_source" {:type "string" :description "[finding-list] Only this producer"}}}})

;; =============================================================================
;; Install
;; =============================================================================

(def memory-types
  {:finding
   {:description "A deduplicated failed or blocking check: one defect, counted sightings, one kanban card."
    :abstraction 2 :duration :medium :mcp? true :catchup nil}})

(defn install!
  "Register the memory type and the memory commands. Returns what was
   installed. Idempotent."
  []
  (doseq [[k v] memory-types] (host-types/register! k v))
  (addon-cmds/contribute! "memory" contributor commands)
  (log/info "findings: installed memory type + commands")
  {:types (vec (keys memory-types)) :commands (vec (keys commands))})
