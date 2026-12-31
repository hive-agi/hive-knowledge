;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.backends.health
  "Shared backend-health probe module.

   Problem this generalizes (bug observed 2026-04-23 in
   `hive-milvus.store.health`): a `health-cache {:alive? true}` that
   stayed `true` for 10+ minutes after the gRPC transport had actually
   died, because the cache was re-verified only on miss and the cached
   value was never invalidated on transport failure.

   This module extracts three orthogonal pieces:

   1. `BackendStatus` — a closed ADT describing the three states a
      backend can be in (`:backend/healthy`, `:backend/degraded`,
      `:backend/down`). Consumers pattern-match via `adt-case`.

   2. `IHealthCheckable` — a narrow protocol (ISP): backends implement
      ONE method, `health-check!`, returning a `Result BackendStatus`.
      Short-timeout, synchronous. The probe primitive calls this.

   3. `probe!` — an expiring-cache-with-jitter primitive that gates
      calls to `health-check!`. Keyed by `backend-id`, TTL defaults to
      30s with +/-25% jitter so multiple consumers don't synchronise
      their health checks. Exposes `invalidate!` so callers who KNOW a
      backend just died (e.g. after catching \"selector manager
      closed\") can force the next probe to refresh.

   The existing hive-milvus.store.health namespace is NOT modified by
   this task — `milvus-adapter` wraps its `health-cache` atom via
   requiring-resolve (dynamic dispatch; hive-knowledge does not depend
   on hive-milvus on the classpath).

   All return values are `hive-dsl.result` Results so consumers can
   chain via `let-ok`.

   Conventions honored:
   - Railway-oriented: every op returns `result/ok` or `result/err`
   - ISP: `IHealthCheckable` has exactly one method
   - SRP: probe primitive only caches; does not classify, reconnect, or log
   - OCP: new backends plug in by implementing `IHealthCheckable`"
  (:require [hive-dsl.adt :refer [defadt adt-case]]
            [hive-dsl.result :as r :refer [rescue]]
            [malli.core :as m]))

;; =============================================================================
;; ADT — BackendStatus
;; =============================================================================

(defadt BackendStatus
  "Health state of a backend at a given instant.

   Variants:
   - :backend/healthy   — backend responded OK
   - :backend/degraded  — backend responded but with a caveat (high
                          latency, partial capability, partition-hint);
                          carries a :reason keyword + human :message
   - :backend/down      — backend is unreachable/broken; carries
                          :reason keyword and :since (long epoch-ms of
                          the first failure, for caller alerting /
                          breaker logic)

   All variants carry :checked-at (long epoch-ms) so the cache and
   consumers can reason about freshness without a second timestamp."
  [:backend/healthy  {:checked-at int?}]
  [:backend/degraded {:checked-at int? :reason keyword? :message string?}]
  [:backend/down     {:checked-at int? :reason keyword? :since int?}])

;; =============================================================================
;; Protocol — IHealthCheckable (narrow ISP surface)
;; =============================================================================

(defprotocol IHealthCheckable
  "A backend that can be polled for liveness.

   The single method is SYNCHRONOUS and short-timeout — probe callers
   rely on that to avoid blocking request-path latency. Impls that need
   a longer check should implement their own proactive background loop
   and have `health-check!` read a cached value (see the milvus
   adapter).

   Return: `hive-dsl.result` Result wrapping a BackendStatus ADT value.
   - (result/ok (backend-status :backend/healthy {...}))   on success
   - (result/err :backend/check-failed {...})              on impl bug

   An impl that can distinguish 'healthy' vs 'down' should return `ok`
   of the appropriate BackendStatus variant — `err` is only for
   failures of the health-check machinery itself (e.g. the adapter
   couldn't read its cache). This keeps 'backend is down' on the happy
   path, which is what the cache needs."
  (health-check! [this]
    "Return a Result<BackendStatus>. Must not throw; must not block
     for more than ~1s."))

;; =============================================================================
;; Cache — expiring, per-backend-id, with jitter
;; =============================================================================

(def default-ttl-ms
  "Default cache TTL for probe results. 30s is long enough to amortise
   check cost across bursts of consumer traffic, short enough that a
   dropped transport is observed before the next dependent request
   completes. Actual TTL per entry is TTL +/- 25% jitter (see
   `jittered-ttl-ms`) so multiple consumers don't synchronise their
   probes."
  30000)

(def ^:private cache
  ;; Process-wide cache: {backend-id {:expires-at long :status BackendStatus}}.
  ;; backend-id is typically a keyword (:milvus, :qdrant, :proximum),
  ;; but any value usable as a map key works.
  (atom {}))

(defn now-ms
  "System/currentTimeMillis indirected through a var so tests and
   downstream shims can `with-redefs` it to a fixed clock. Public on
   purpose — tests need to rebind it."
  []
  (System/currentTimeMillis))

(defn jittered-ttl-ms
  "Apply +/-25% jitter to `ttl-ms` so consumers don't synchronise their
   probe calls. Pure given `rand-fn`; defaults to clojure.core/rand but
   tests inject a deterministic rand.

   Public so tests and downstream health modules can reuse the jitter
   shape without duplicating the constant."
  ([ttl-ms]
   (jittered-ttl-ms ttl-ms rand))
  ([ttl-ms rand-fn]
   (let [jitter (long (* ttl-ms 0.25 (- (rand-fn) 0.5) 2))]
     (max 100 (+ (long ttl-ms) jitter)))))

(defn- fresh?
  "Is the cache entry still valid at `now`?
   Guards against in-flight sentinels (no :expires-at) and missing
   entries (nil)."
  [entry now]
  (when-let [exp (:expires-at entry)]
    (< now exp)))

;; =============================================================================
;; Internal — lock-protected single-flight via atom CAS
;; =============================================================================
;;
;; The cache-miss path uses a per-backend-id in-flight sentinel so
;; concurrent probes don't double-call `health-check!` on the backend.
;; We piggy-back on the same cache atom by storing a `:in-flight
;; Promise` while the probe is running; concurrent callers wait on the
;; promise instead of issuing their own call.

(defn- install-in-flight!
  "CAS-install an :in-flight promise if no fresh entry exists.
   Returns {:own? true :promise p} for the caller that installed it,
   or {:own? false :entry e} for a reader of a fresh entry, or
   {:own? false :promise pp} for a caller that must wait on an
   already-in-flight probe."
  [backend-id now]
  (let [p (promise)
        result (atom nil)]
    (swap! cache
           (fn [m]
             (let [entry (get m backend-id)]
               (cond
                 (fresh? entry now)
                 (do (reset! result {:own? false :entry entry}) m)

                 (:in-flight entry)
                 (do (reset! result {:own? false :promise (:in-flight entry)}) m)

                 :else
                 (do (reset! result {:own? true :promise p})
                     (assoc m backend-id {:in-flight p}))))))
    @result))

(defn- store-result!
  "Record a fresh (status + expiry) for `backend-id`, deliver to any
   waiters on the in-flight promise, and return the stored entry."
  [backend-id status ttl-ms jitter-fn]
  (let [ttl   (jitter-fn ttl-ms)
        entry {:expires-at (+ (now-ms) ttl)
               :status     status}
        prev  (get @cache backend-id)]
    (swap! cache assoc backend-id entry)
    (when-let [p (:in-flight prev)]
      (deliver p status))
    entry))

(defn- clear-in-flight-on-failure!
  "When health-check! itself errors, remove the sentinel so the next
   caller retries instead of hanging on the stale promise."
  [backend-id err]
  (let [prev (get @cache backend-id)]
    (when (:in-flight prev)
      (swap! cache (fn [m]
                     (if (identical? (get m backend-id) prev)
                       (dissoc m backend-id)
                       m)))
      (deliver (:in-flight prev) ::failed))
    err))

;; =============================================================================
;; Public API
;; =============================================================================

(defn invalidate!
  "Force the next `probe!` for `backend-id` to call `health-check!`
   again. Call this from supervisors / callers that observe a backend
   failure out-of-band (e.g. after catching `selector manager closed`
   in a milvus RPC wrapper). Idempotent; no-op if no entry exists."
  [backend-id]
  (swap! cache dissoc backend-id)
  nil)

(defn invalidate-all!
  "Clear the entire cache. Hook for JVM restart / backend reconfig."
  []
  (reset! cache {})
  nil)

(defn cached-status
  "Peek the cache without calling `health-check!`. Returns the cached
   BackendStatus, or nil if no (non-in-flight) entry exists for
   `backend-id`. Use sparingly — intentionally does NOT check
   freshness; tests and diagnostics only. Production callers should go
   through `probe!`."
  [backend-id]
  (let [e (get @cache backend-id)]
    (when (and e (not (:in-flight e)))
      (:status e))))

(defn probe!
  "Return (Result BackendStatus) for `backend-id`, consulting the
   cache.

   - Cache hit (entry exists and now < :expires-at): return cached
     status wrapped in (result/ok ...).
   - Cache miss OR `force?` true: call `(health-check! backend)`,
     store the resulting BackendStatus, return it.

   Concurrent probes for the same `backend-id` are coalesced: only the
   first caller actually invokes `health-check!`; others block on an
   internal promise (up to `ttl-ms`) and then read the freshly-stored
   entry. This avoids thundering-herd on flaky transports.

   `opts` keys:
   - :ttl-ms     TTL for a fresh entry (default `default-ttl-ms`).
   - :force?     Ignore cache; always call health-check!.
   - :jitter-fn  fn of ttl-ms returning jittered TTL (default
                 `jittered-ttl-ms`). Tests override with `identity` for
                 deterministic expiry.

   The impl's `health-check!` is expected to return
   (result/ok (backend-status :backend/...)) — a successful
   health-check! that reports `:backend/down` is NOT an error. `err` is
   reserved for failures of the health-check machinery itself."
  ([backend backend-id]
   (probe! backend backend-id {}))
  ([backend backend-id {:keys [ttl-ms force? jitter-fn]
                        :or   {ttl-ms    default-ttl-ms
                               jitter-fn jittered-ttl-ms}}]
   (let [now (now-ms)]
     (if force?
       (do (invalidate! backend-id)
           (probe! backend backend-id {:ttl-ms    ttl-ms
                                       :jitter-fn jitter-fn}))
       (let [flight (install-in-flight! backend-id now)]
         (cond
           ;; Fresh cache entry — return immediately.
           (:entry flight)
           (r/ok (get-in flight [:entry :status]))

           ;; Another caller is in-flight — wait on their promise.
           (not (:own? flight))
           (let [v (deref (:promise flight) ttl-ms ::timeout)]
             (if (= v ::timeout)
               (r/err :backend/probe-timeout
                      {:backend-id backend-id :waited-ms ttl-ms})
               (if (= v ::failed)
                 (r/err :backend/probe-failed
                        {:backend-id backend-id})
                 (r/ok v))))

           ;; We own the in-flight slot — actually call health-check!.
           :else
           (let [result (try (health-check! backend)
                             (catch Throwable t
                               (r/err :backend/check-threw
                                      {:backend-id backend-id
                                       :message    (.getMessage t)})))]
             (if (r/ok? result)
               (let [status (:ok result)]
                 (store-result! backend-id status ttl-ms jitter-fn)
                 (r/ok status))
               (do (clear-in-flight-on-failure! backend-id result)
                   result)))))))))

;; =============================================================================
;; Milvus adapter — read-only wrapper over existing
;; hive-milvus.store.health infrastructure
;; =============================================================================
;;
;; Why requiring-resolve: hive-knowledge does not depend on hive-milvus
;; on the classpath (and shouldn't — dependency inversion). The
;; adapter looks up the atom/fn at call time; if hive-milvus is not
;; loaded, `health-check!` returns an err so consumers can decide
;; whether that's fatal.

(defn- resolve-milvus-health-cache
  "Best-effort lookup of hive-milvus.store.health/health-cache atom.
   Returns the deref'd map or nil."
  []
  (when-let [v (rescue nil
                 (requiring-resolve 'hive-milvus.store.health/health-cache))]
    (rescue nil
      @(deref v))))

(defn- milvus-status-from-cache
  "Translate the milvus health-cache shape
     {:ts long :alive? bool}
   into a BackendStatus ADT value. `now` is passed in for
   deterministic testing."
  [{:keys [ts alive?]} now]
  (cond
    (nil? ts)
    (backend-status :backend/down
                    {:checked-at now
                     :reason     :milvus/no-health-cache
                     :since      now})

    alive?
    (backend-status :backend/healthy {:checked-at (long ts)})

    :else
    (backend-status :backend/down
                    {:checked-at (long ts)
                     :reason     :milvus/cache-reports-dead
                     :since      (long ts)})))

(defrecord MilvusAdapter [resolve-cache-fn clock-fn]
  IHealthCheckable
  (health-check! [_]
    (let [cache-val (resolve-cache-fn)
          now       (clock-fn)]
      (if (nil? cache-val)
        (r/err :backend/check-failed
               {:backend-id :milvus
                :reason     :milvus/health-cache-absent
                :message    "hive-milvus.store.health/health-cache not loaded"})
        (r/ok (milvus-status-from-cache cache-val now))))))

(defn milvus-adapter
  "Return an `IHealthCheckable` that wraps the existing
   `hive-milvus.store.health/health-cache` atom. READ-ONLY: does not
   mutate the upstream cache, does not kick reconnect loops, does not
   reach into `ensure-live!`. Those concerns stay in hive-milvus.

   `store` argument is accepted for signature compatibility with
   future adapters that need it; this impl ignores it.

   Options:
   - :resolve-cache-fn — overrides the requiring-resolve path (tests
                        inject a thunk returning a canned map).
   - :clock-fn         — zero-arg fn returning epoch-ms
                        (default `now-ms`).

   Usage:
     (def milvus-health (milvus-adapter my-store))
     (probe! milvus-health :milvus)"
  ([store]
   (milvus-adapter store {}))
  ([_store {:keys [resolve-cache-fn clock-fn]
            :or   {resolve-cache-fn resolve-milvus-health-cache
                   clock-fn         now-ms}}]
   (->MilvusAdapter resolve-cache-fn clock-fn)))

;; =============================================================================
;; Pattern-match helper (re-exported adt-case — consumers shouldn't
;; need to `:require [hive-dsl.adt]` just to match).
;; =============================================================================

(defn status-summary
  "Human-readable one-line string for a BackendStatus. Handy in logs /
   diagnostics. Exhaustive via adt-case — adding a BackendStatus
   variant forces this to be updated at compile time."
  [status]
  (adt-case BackendStatus status
    :backend/healthy
    (str "healthy @ " (:checked-at status))

    :backend/degraded
    (str "degraded @ " (:checked-at status)
         " reason=" (:reason status)
         " msg=" (:message status))

    :backend/down
    (str "down @ " (:checked-at status)
         " reason=" (:reason status)
         " since=" (:since status))))

(def BackendStatusValue
  "Malli shape of a BackendStatus ADT value (closed over its three variants)."
  [:multi {:dispatch :adt/variant}
   [:backend/healthy
    [:map [:adt/type [:= :BackendStatus]] [:adt/variant [:= :backend/healthy]]
     [:checked-at :int]]]
   [:backend/degraded
    [:map [:adt/type [:= :BackendStatus]] [:adt/variant [:= :backend/degraded]]
     [:checked-at :int] [:reason :keyword] [:message :string]]]
   [:backend/down
    [:map [:adt/type [:= :BackendStatus]] [:adt/variant [:= :backend/down]]
     [:checked-at :int] [:reason :keyword] [:since :int]]]])

(def ^:private HealthCheckable
  [:fn {:gen/return (->MilvusAdapter (constantly nil) (constantly 0))}
   #(satisfies? IHealthCheckable %)])

(def ^:private ProbeResult
  [:or [:map [:ok BackendStatusValue]]
   [:map [:error [:enum :backend/probe-timeout :backend/probe-failed
                  :backend/check-threw :backend/check-failed]]]])

(m/=> now-ms [:=> [:cat] :int])

(m/=> jittered-ttl-ms
      [:function
       [:=> [:cat number?] :int]
       [:=> [:cat number? [:fn {:gen/return (constantly 0.5)} ifn?]] :int]])

(m/=> invalidate! [:=> [:cat :any] :nil])

(m/=> invalidate-all! [:=> [:cat] :nil])

(m/=> cached-status [:=> [:cat :any] [:maybe BackendStatusValue]])

(m/=> probe!
      [:function
       [:=> [:cat HealthCheckable :any] ProbeResult]
       [:=> [:cat HealthCheckable :any
             [:maybe [:map [:ttl-ms {:optional true} :int]
                      [:force? {:optional true} :boolean]
                      [:jitter-fn {:optional true} [:fn {:gen/return identity} ifn?]]]]]
        ProbeResult]])

(m/=> milvus-adapter
      [:function
       [:=> [:cat :any] HealthCheckable]
       [:=> [:cat :any [:maybe [:map [:resolve-cache-fn {:optional true} [:fn {:gen/return (constantly nil)} ifn?]]
                                 [:clock-fn {:optional true} [:fn {:gen/return (constantly 0)} ifn?]]]]]
        HealthCheckable]])

(m/=> status-summary [:=> [:cat BackendStatusValue] :string])
