(ns hive-knowledge.audit.kondo-sync
  "Lint-config sync driven by carto scan completion.

   Three layers:
     decision  — pure: should this project sync now?
     boundary  — effectful: copy dependency-exported configs, then heal
     observer  — IEventObserver registered against :carto/scan-finished

   The boundary takes its effects as data (`default-effects`), so a caller may
   substitute any of them."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [hive.events.observer :as observer]
            [hive-knowledge.audit.kondo-heal-apply :as heal]
            [malli.core :as m]
            [taoensso.timbre :as log]))

;; =============================================================================
;; Decision (pure)
;; =============================================================================

(def default-min-interval-ms
  "Debounce window between syncs of the same project."
  (* 10 60 1000))

(defn sync-decision
  "Whether `project-id` should sync now.

   ctx keys: :project-id :root :now-ms :last-sync-ms :min-interval-ms :enabled?
   Returns {:sync? bool :reason keyword}, reason one of
   :disabled :no-project :no-root :debounced :ready."
  [{:keys [project-id root now-ms last-sync-ms min-interval-ms enabled?]
    :or   {min-interval-ms default-min-interval-ms enabled? true}}]
  (cond
    (not enabled?)                    {:sync? false :reason :disabled}
    (str/blank? (str project-id))     {:sync? false :reason :no-project}
    (str/blank? (str root))           {:sync? false :reason :no-root}
    (and last-sync-ms now-ms
         (< (- now-ms last-sync-ms)
            min-interval-ms))         {:sync? false :reason :debounced}
    :else                             {:sync? true  :reason :ready}))

(defn event->project
  "Extract {:project-id :root} from a :carto/scan-finished context."
  [context]
  (let [payload (some-> context :coeffects :event second)]
    {:project-id (some-> payload :project-id str not-empty)
     :root       (some-> (or (:root payload) (:directory payload) (:scope payload))
                         str not-empty)}))

;; =============================================================================
;; Boundary (effects as data)
;; =============================================================================

(defn- classpath
  "Resolve `root`'s classpath, test alias included. nil when unresolvable."
  [root]
  (let [{:keys [exit out]} (sh/sh "clojure" "-A:test" "-Spath" :dir root)]
    (when (zero? exit) (str/trim out))))

(defn- copy-configs!
  "Copy dependency-exported clj-kondo configs into root/.clj-kondo/imports/."
  [root]
  (when-let [cp (classpath root)]
    (zero? (:exit (heal/kondo-run root ["--lint" cp "--dependencies" "--parallel"
                                        "--copy-configs"])))))

(def default-effects
  "Effect fns used by `sync!`. Replace any key to redirect the side effects."
  {:preview       (fn [root] (heal/heal-preview root ["src" "test"]))
   :copy-configs! copy-configs!
   :heal!         (fn [root] (heal/apply-heal! root ["src" "test"] :dry-run? false))})

(defn sync!
  "Sync `root`'s lint config. Returns a report map.

   Lints first and returns {:status :clean} without further work when the
   project has no errors. Otherwise copies exported configs, re-lints, and
   heals only what remains."
  ([root] (sync! root default-effects))
  ([root {:keys [preview copy-configs! heal!]}]
   (let [before (preview root)]
     (if (zero? (:errors before 0))
       {:status :clean :errors 0}
       (let [copied? (boolean (copy-configs! root))
             after   (preview root)]
         (if (zero? (:errors after 0))
           {:status :synced :copied? copied?
            :errors-before (:errors before) :errors-after 0}
           (let [healed (heal! root)]
             {:status :healed :copied? copied?
              :errors-before (:errors before)
              :errors-after  (:errors (preview root))
              :heal healed})))))))

;; =============================================================================
;; Observer
;; =============================================================================

(defonce ^:private state (atom {:enabled? true :last-sync {}}))

(defn set-enabled!
  "Enable or disable scan-driven syncing. Returns the new value."
  [enabled?]
  (:enabled? (swap! state assoc :enabled? (boolean enabled?))))

(defn last-syncs
  "Map of {project-id last-sync-epoch-ms}."
  []
  (:last-sync @state))

(defn- run-async! [f] (future (f)))

(defn resolve-root
  "Late-bound project-id -> on-disk project root, for a payload that carries
   no root of its own. nil when carto is absent or the path is not a directory."
  [project-id]
  (try
    (when-let [f (requiring-resolve 'hive-carto.cartography.config/scope->project-dir)]
      (let [p (f project-id)]
        (when (and (string? p) (.isDirectory (io/file p))) p)))
    (catch Throwable _ nil)))

(defn handle-scan-finished!
  "Decide, then sync off-thread when the decision says so.
   Returns the decision map. `opts` may supply :effects and :run — the latter
   receives a thunk and is responsible for executing it."
  ([context] (handle-scan-finished! context {}))
  ([context {:keys [effects run] :or {effects default-effects run run-async!}}]
   (let [{:keys [project-id root]} (event->project context)
         root     (or root (resolve-root project-id))
         now      (System/currentTimeMillis)
         decision (sync-decision {:project-id   project-id
                                  :root         root
                                  :now-ms       now
                                  :last-sync-ms (get (last-syncs) project-id)
                                  :enabled?     (:enabled? @state)})]
     (log/debug "kondo-sync decision" project-id root (:reason decision))
     (when (:sync? decision)
       (swap! state assoc-in [:last-sync project-id] now)
       (run (fn []
              (try
                (when (.isDirectory (io/file root))
                  (log/debug "kondo-sync" project-id (sync! root effects)))
                (catch Throwable t
                  (log/debug t "kondo-sync failed" project-id))))))
     decision)))

(defrecord KondoSyncObserver [id]
  observer/IEventObserver
  (observer-id [_] id)
  (observes? [_ event-id] (= :carto/scan-finished event-id))
  (on-event [_ context] (handle-scan-finished! context)))

(defn install!
  "Register the scan-driven kondo sync observer. Idempotent."
  []
  (observer/register-observer! (->KondoSyncObserver ::kondo-sync)))

(defn uninstall!
  "Deregister the observer."
  []
  (observer/remove-observer! ::kondo-sync))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private Effects
  [:map
   [:preview [:fn {:gen/return (fn [_root] {:errors 0})} ifn?]]
   [:copy-configs! [:fn {:gen/return (fn [_root] true)} ifn?]]
   [:heal! [:fn {:gen/return (fn [_root] {:status :noop})} ifn?]]])

(def ^:private Decision
  [:map [:sync? :boolean]
   [:reason [:enum :disabled :no-project :no-root :debounced :ready]]])

(m/=> sync-decision
      [:=> [:cat [:map [:project-id {:optional true} :any]
                  [:root {:optional true} :any]
                  [:now-ms {:optional true} [:maybe :int]]
                  [:last-sync-ms {:optional true} [:maybe :int]]
                  [:min-interval-ms {:optional true} :int]
                  [:enabled? {:optional true} :boolean]]]
       Decision])

(m/=> event->project
      [:=> [:cat [:maybe :map]]
       [:map [:project-id [:maybe :string]] [:root [:maybe :string]]]])

(m/=> sync!
      [:function
       [:=> [:cat :string] :map]
       [:=> [:cat :string Effects]
        [:map [:status [:enum :clean :synced :healed]]]]])

(m/=> set-enabled! [:=> [:cat :any] :boolean])
(m/=> last-syncs [:=> [:cat] [:map-of :string :int]])
(m/=> resolve-root [:=> [:cat [:maybe :string]] [:maybe :string]])
(m/=> handle-scan-finished!
      [:function
       [:=> [:cat [:maybe :map]] Decision]
       [:=> [:cat [:maybe :map]
             [:map [:effects {:optional true} Effects]
              [:run {:optional true} [:fn {:gen/return (fn [_thunk] nil)} ifn?]]]]
        Decision]])
(m/=> install! [:=> [:cat] :keyword])
;; hive.events.observer/remove-observer! answers nil, always.
(m/=> uninstall! [:=> [:cat] :nil])
