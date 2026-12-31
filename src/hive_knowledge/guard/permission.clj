;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.permission
  "Project permissions requested by an agent and granted by the operator.
   Values and validation only; guard.ask owns the consent and store."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-knowledge.guard.consent :as consent]
            [malli.core :as m]))

(def max-minutes 480)

(def Permission
  "An operator-granted project permission, as `grant` builds it. Open: the
   request's :reason rides along."
  [:map
   [:session :string] [:project :string]
   [:duration [:enum :session :timed]]
   [:granted-by :string]
   [:approved-via :keyword]
   [:consent consent/Evidence]
   [:granted-at :int]
   [:expires-at [:maybe :int]]])

(def SessionGrant
  "What one operator yes earns a session: every named project, for the rest
   of that session."
  [:map [:session :string] [:projects [:set :string]]])

(def PermissionResult
  "The Result a permission request answers: the grant, or why none was made."
  [:or
   [:map [:ok Permission]]
   [:map [:error :keyword] [:message {:optional true} [:maybe :string]]]])

(defn target
  "A single session and project, or an error. Paths, worktree scope ids and
   all-project requests are not project permissions."
  [{:keys [session project]}]
  (cond
    (not (and (string? session) (not (str/blank? session))))
    (r/err :guard/permission-invalid {:message "a permission names a session"})

    ;; The first character must be a letter or digit: "." and ".." pass a
    ;; per-character allowlist but are path segments, not project ids.
    (not (and (string? project) (not (str/blank? project)) (not= "all" project)
              (Character/isLetterOrDigit ^char (first project))
              (every? #(or (Character/isLetterOrDigit ^char %) (contains? #{\- \_ \.} %)) project)))
    (r/err :guard/permission-invalid {:message "a permission names one project id, never all or a path"})

    :else (r/ok {:session session :project project})))

(defn agent-request
  "Validate an ungranted request. Default: the rest of the named session.
   Supplying minutes requests a timed permission (1..480 minutes). Explicit
   duration=session cannot also name minutes. Only the consent answer grants."
  [{:keys [duration minutes reason] :as params}]
  (let [d (or duration (if (some? minutes) "timed" "session"))
        mins (cond (integer? minutes) minutes
                   (string? minutes) (parse-long (str/trim minutes)))]
    (cond
      (seq (apply dissoc params [:session :project :duration :minutes :reason]))
      (r/err :guard/permission-invalid {:message "a permission request accepts only session, project, duration, minutes and reason; it cannot supply a grant"})

      (not (and (string? reason) (not (str/blank? reason))))
      (r/err :guard/permission-invalid {:message "a permission request needs a reason for the operator"})

      (not (contains? #{"session" "timed"} d))
      (r/err :guard/permission-invalid {:message "duration must be session or timed"})

      (and (= "session" d) (some? minutes))
      (r/err :guard/permission-invalid {:message "a session permission does not take minutes; use duration=timed"})

      (and (= "timed" d) (not (and mins (<= 1 mins max-minutes))))
      (r/err :guard/permission-invalid {:message (str "a timed permission needs minutes between 1 and " max-minutes)})

      :else
      (r/let-ok [t (target params)]
        (r/ok (cond-> (assoc t :duration (keyword d) :reason reason)
                (= "timed" d) (assoc :minutes mins)))))))

(defn grant
  "The permission after the operator's yes, whose `evidence`
   (consent/Evidence) it carries; the approver is the one the evidence names.
   Timed expiry starts at that yes. There is no arity without evidence
   (review 20261204185354-1ce6b7a8, step 2)."
  [{:keys [duration minutes] :as req} now evidence]
  (-> req
      (dissoc :minutes)
      (assoc :granted-by (:consent/approver evidence) :granted-at now
             :approved-via (consent/approved-via evidence)
             :consent evidence
             :expires-at (when (= :timed duration) (+ now (* minutes 60000))))))

(defn active?
  "True until expiry; session permissions last for this JVM's session state."
  [g now]
  (boolean (and g (or (nil? (:expires-at g)) (< now (:expires-at g))))))

(defn consent-request
  "An existing IConsent guard-ask carrying the exact scope and duration."
  [{:keys [session project duration minutes reason]}]
  {:kind :guard-ask
   :tool "a project permission"
   :call (str "for session " session " into project " project
              (if (= :session duration) " for the rest of this session"
                  (str " for " minutes " minutes")))
   :rule-id "guard/session-project-scope"
   :reason (str reason ". Later calls by this session into this project will not ask again during that period. "
                "Other projects, sessions and guard rules remain subject to their own checks.")})

(m/=> target [:=> [:cat :map] :map])
(m/=> agent-request [:=> [:cat :map] :map])
(m/=> grant [:=> [:cat :map :int consent/Evidence] Permission])
(m/=> active? [:=> [:cat [:maybe :map] :int] :boolean])
(m/=> consent-request [:=> [:cat :map]
                       [:map [:kind [:= :guard-ask]] [:tool :string]
                        [:call :string] [:rule-id :string] [:reason :string]]])
