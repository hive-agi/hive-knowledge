;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.broker
  "Single-instance resource broker for hive-knowledge.

   `make-broker` is the factory: resolved BrokerConfig -> started
   `hive-weave.broker/IResourceBroker`. `broker` is the lazy per-JVM instance
   built from BrokerConfig on first use. Nothing starts at namespace load: the
   heap sentinel's scheduler thread only exists once `broker` (or `make-broker`)
   is called, and `shutdown-broker!` releases it.

   `make-broker`, `broker` and `shutdown-broker!` take optional `:start-fn` /
   `:stop-fn` ports (defaults `hive-weave.broker/start-broker!` and
   `stop-broker!`) so tests run without a live sentinel."
  (:require [hive-dsl.result :as r]
            [hive-knowledge.broker.config :as cfg]
            [hive-weave.broker :as weave-broker]
            [hive-weave.heap :as heap]
            [taoensso.timbre :as log]
            [malli.core :as m]))

(defn transition-entry
  "Pure: heap sentinel transition -> loggable entry carrying both states plus
   the sample's heap stats. A nil sample yields nil stats rather than throwing."
  [prev new sample]
  {:event    :broker/heap-transition
   :from     prev
   :to       new
   :fraction (:fraction sample)
   :used     (:used sample)
   :max      (:max sample)
   :total    (:total sample)
   :free     (:free sample)})

(defn log-transition!
  "Default `heap-observe!` sink: one :info line per heap state transition."
  [entry]
  (log/info "broker heap transition" (:from entry) "->" (:to entry) entry))

(defn heap-observe!
  "Register a transition logger on broker `b`'s heap sentinel, so every
   :normal/:high/:critical change is logged with fraction + heap stats before
   pressure can kill the JVM. Nil-safe: a nil or sentinel-less broker (test
   stubs) is returned unchanged. Re-registering replaces the previous logger.

   Opts: :log-fn (default `log-transition!`) receives the `transition-entry`."
  ([b] (heap-observe! b {}))
  ([b {:keys [log-fn] :or {log-fn log-transition!}}]
   (let [sentinel (when (map? b) (:sentinel b))]
     (when (instance? hive_weave.heap.Sentinel sentinel)
       (heap/register-observer! sentinel ::transition-log
                                (fn [prev new sample]
                                  (log-fn (transition-entry prev new sample)))))
     b)))

(defn make-broker
  "Map a resolved BrokerConfig into `start-broker!` opts and start a broker,
   then register the `heap-observe!` transition logger on it.
   Returns the IResourceBroker. Caller owns it and must `weave-broker/stop-broker!`.

   Opts: :start-fn (default `hive-weave.broker/start-broker!`) - the port that
   receives the opts map; :log-fn - see `heap-observe!`."
  ([config] (make-broker config {}))
  ([config {:keys [start-fn log-fn] :or {start-fn weave-broker/start-broker!}}]
   (heap-observe! (start-fn (cfg/broker-opts config))
                  (cond-> {} log-fn (assoc :log-fn log-fn)))))

(defonce ^{:private true
           :doc "The per-JVM broker. nil until first `broker` call."}
  instance
  (atom nil))

(defn broker
  "The single per-JVM IResourceBroker, started lazily from BrokerConfig on first
   call. Throws ex-info :broker/config-invalid when BrokerConfig cannot resolve.

   Opts (for tests): :resolve-fn (default `cfg/resolve-broker-config`),
   :start-fn (see `make-broker`)."
  ([] (broker {}))
  ([{:keys [resolve-fn start-fn]
     :or   {resolve-fn cfg/resolve-broker-config}}]
   (or @instance
       (locking instance
         (or @instance
             (let [res (resolve-fn)]
               (when-not (r/ok? res)
                 (throw (ex-info "BrokerConfig failed to resolve"
                                 {:type :broker/config-invalid :error res})))
               (reset! instance
                       (make-broker (:ok res)
                                    (cond-> {} start-fn (assoc :start-fn start-fn))))))))))

(defn shutdown-broker!
  "Stop the per-JVM broker if one was started and clear it so the next `broker`
   call re-initialises. Returns true when a broker was stopped.

   Opts: :stop-fn (default `hive-weave.broker/stop-broker!`)."
  ([] (shutdown-broker! {}))
  ([{:keys [stop-fn] :or {stop-fn weave-broker/stop-broker!}}]
   (locking instance
     (if-let [b @instance]
       (do (stop-fn b)
           (reset! instance nil)
           true)
       false))))

(defn broker-stats
  "Merged {:gate ... :heap ...} snapshot of broker `b` (default: the per-JVM
   broker, WITHOUT starting it). Nil-safe: returns nil when no broker has been
   started or `b` is not an IResourceBroker."
  ([] (broker-stats @instance))
  ([b]
   (when (satisfies? weave-broker/IResourceBroker b)
     (weave-broker/broker-stats b))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def HeapState
  "A heap sentinel state (hive-weave.heap): :normal / :high / :critical."
  [:keyword {:gen/schema [:enum :normal :high :critical]}])

(def TransitionEntry
  "Loggable heap transition: both states plus the sample's heap stats (nil
   stats for a nil sample)."
  [:map {:closed true}
   [:event [:= :broker/heap-transition]]
   [:from [:maybe HeapState]]
   [:to [:maybe HeapState]]
   [:fraction [:maybe number?]]
   [:used [:maybe number?]]
   [:max [:maybe number?]]
   [:total [:maybe number?]]
   [:free [:maybe number?]]])

(def ^:private Port
  [:fn {:gen/return identity :error/message "should be callable"} ifn?])

(def ^:private BrokerOpts
  [:map
   [:start-fn {:optional true} Port]
   [:stop-fn {:optional true} Port]
   [:resolve-fn {:optional true} Port]
   [:log-fn {:optional true} Port]])

(m/=> transition-entry
      [:=> [:cat [:maybe HeapState] [:maybe HeapState]
            [:maybe [:map [:fraction {:optional true} [:maybe number?]]
                     [:used {:optional true} [:maybe number?]]
                     [:max {:optional true} [:maybe number?]]
                     [:total {:optional true} [:maybe number?]]
                     [:free {:optional true} [:maybe number?]]]]]
       TransitionEntry])
(m/=> log-transition! [:=> [:cat TransitionEntry] :nil])
;; heap-observe!, make-broker and broker return the broker their port built
;; (any IResourceBroker or test stub); they are exempted in the coverage gate
;; rather than given an :any-saturated contract.
(m/=> shutdown-broker! [:function
                        [:=> [:cat] :boolean]
                        [:=> [:cat [:maybe BrokerOpts]] :boolean]])
(m/=> broker-stats [:function
                    [:=> [:cat] [:maybe :map]]
                    [:=> [:cat :any] [:maybe :map]]])
