;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.findings.store
  "Boundary: findings in and out of the memory store, and the kanban card a
   first sighting opens.

   Every function takes the store (a hive-spi IMemoryStore) and, where a card
   is involved, a CARD SINK (`ICardSink`) as its first arguments, so a test
   hands in stubs and the live addon hands in the active store and the
   hive-spi kanban port. The decisions are made by
   hive-knowledge.findings.core; this namespace only reads and writes.

   Shape copied from hive-knowledge.friction.store (read-failure, record!,
   resolve!): a failed read answers {:status :store-unavailable} and writes
   nothing.

   Concurrency, and its limit. The record store has no compare-and-set, and
   the production store reads at bounded staleness: a read a few seconds
   after a write may not see it. One hive process is the only writer of
   findings. So correctness INSIDE the process comes from two things.

   1. A lock per fingerprint: 64 striped ReentrantLocks, taken with a
      bounded `tryLock` (`*lock-wait-ms*`, 10 s). A caller that cannot get it
      answers {:status :busy} and writes nothing. The lock covers the store
      reads and writes of one report and NEVER the card sink: phase 1 writes
      the entry and puts an opening mark (owner token and time) in the memo,
      the sink runs with no lock held, phase 2 remembers the card id and
      then links it under the lock. A sighting that sees a fresh mark opens
      no card (:card-opening? true); a mark older than
      `*card-open-bound-ms*` (60 s) may be taken over. An opener whose mark
      was taken over neither links nor remembers its card: it answers
      :card-error {:error :findings/card-open-superseded :card-id <its card>
      :current <the remembered card>}. The ONE exception is a taker that
      superseded but then opened nothing itself (its own sink failed), so no
      current card exists: rather than orphan the late card, its opener
      ADOPTS it -- links and remembers it, with :current nil and :adopted?
      true in the same answer. A late card is thus never silently dropped,
      and a later sighting answers it (review round 4, N12; decision
      amendment 20261204002711, point 3).
   2. A read-your-writes memo: fingerprint -> the entry as this process last
      wrote it, trusted for `memo-ttl-ms` (5 min) over a store read. An entry
      younger than `memo-retain-ms` (60 s), with a fresh opening mark, or
      whose remembered card id is not yet among its stored finding-card tags
      (:card-linked? false) is never evicted while the map is under
      `memo-hard-max`; below that ceiling the map grows rather than drop one,
      and the next record! of such a fingerprint writes the card tag. Past the
      ceiling the oldest are dropped anyway, loudly, and a dropped unlinked
      entry can cost a second card on its next sighting. Eviction runs at most
      once per second (and always after a clock that did not move forward),
      only past `memo-max`, in one pass over the map. Ages are monotonic
      (System/nanoTime). An InterruptedException caught around a lock wait
      restores the thread's interrupt flag.

   Limits that stay (an earlier design decision, section 3):
   - Two hive processes can each open a card for one finding and overwrite
     each other's sighting tags. ACROSS processes there is no lock: they
     converge on one entry only because its id is deterministic
     (`fc/entry-id`), and every backend overwrites on an existing id. One
     process writes findings.
   - A process that dies between the card creation and the link write opens
     a second card after its restart.
   - The memo trusts this process's last write for 5 minutes, so an edit made
     outside `record!` and `resolve!` in that window can be overwritten by
     the next sighting.
   - Correctness after a memo miss needs the store's read staleness to be
     shorter than the 60 s retention.
   - Later sightings cannot append to the card: hive-spi IKanbanWrite has no
     append method, so they answer :card-note.
   - A slow store delays every report of the same lock stripe, up to the
     lock wait; past it those reports answer :busy.

   Limits added by decision amendment 20261203223457-4b97b135:
   - A card sink slower than the 60 s takeover bound gives a second card,
     which the late opener names in its answer
     (:findings/card-open-superseded with its card id and the current one).
   - During a burst of new fingerprints the memo grows past 2048 entries for
     up to 5 minutes (young entries are never evicted).
   - A caller answers {:status :busy} when a slow store holds its lock
     stripe past 10 s. Nothing is written; the caller retries."
  (:require [hive-knowledge.findings.core :as fc]
            [hive-spi.memory.contract :as contract]
            [hive-spi.memory.ports :as ports]
            [hive-spi.memory.registry :as registry]
            [taoensso.timbre :as log])
  (:import [java.util.concurrent TimeUnit]
           [java.util.concurrent.locks ReentrantLock]))

;; =============================================================================
;; Card sink
;; =============================================================================

(defprotocol ICardSink
  "Where a finding's kanban card is opened and annotated. Neither method
   throws: each answers {:ok {:id ..}} or {:err {:error kw :message ..}}."
  (open-card! [this request]
    "REQUEST is {:title :description :priority :tags [:directory]}
     (hive-spi.kanban/CreateRequest). Answers {:ok {:id card-id}}.")
  (append-line! [this card-id line]
    "Append the one LINE to the card's description. Answers {:ok {:id ..}}."))

(defrecord SpiCardSink []
  ICardSink
  (open-card! [_ request]
    ;; hive-spi's CreateRequest has no idempotency key and no explicit id, so
    ;; a second process can open a second card; see the namespace docstring.
    (try
      (if-let [create! (requiring-resolve 'hive-spi.kanban.registry/create-task!)]
        (create! request)
        {:err {:error :findings/no-kanban-port}})
      (catch Throwable t
        {:err {:error :findings/card-open-failed :message (ex-message t)}})))
  (append-line! [_ _card-id _line]
    ;; hive-spi's IKanbanWrite has create-task! and transition! only: there is
    ;; no description-append method. Open until the port grows one.
    {:err {:error :findings/append-unsupported
           :message "the hive-spi kanban port has no description-append method"}}))

(defn spi-card-sink
  "The live card sink: opens cards through hive-spi.kanban.registry (a Noop
   answer, {:err :kanban/provider-unavailable}, when no provider is wired)."
  []
  (->SpiCardSink))

;; =============================================================================
;; Collect
;; =============================================================================

(defn read-failure
  "The store failure a read answered, or nil when R is a real answer (an
   entry, a sequence of entries, or nil for absence). A store whose backend
   is down answers a map such as {:success? false :error :circuit-open}: a
   failed read, never an absent entry. (Copied from friction.store.)"
  [r]
  (when (and (map? r)
             (or (contract/failure? r)
                 (and (contains? r :error) (not (string? (:id r))))))
    {:error  (let [e (:error r)] (if (keyword? e) e (pr-str e)))
     :result (pr-str r)}))

(defn- unavailable [read failure]
  (merge {:status  :store-unavailable
          :read    read
          :message (str "the memory store failed the " (name read) " read ("
                        (pr-str (:error failure))
                        "); the finding was not judged, retry when the store answers")}
         failure))

(defn- written? [res]
  (and (some? res) (not (contract/failure? res))))

(defn find-by-fingerprint
  "The stored finding whose fingerprint is FP, or nil. Read BY the
   deterministic id (`fc/entry-id`), as `record!` reads, so the two agree
   under a stale tag index. A failed read answers nil too; `record!` is the
   path that tells absence from failure."
  [store fp]
  (let [r (ports/get-entry store (fc/entry-id fp))]
    (when (and (map? r) (not (read-failure r))) r)))

;; =============================================================================
;; Card calls
;; =============================================================================

(defn- open-card
  "Open the card for a finding. {:card-id id} or {:card-error err}."
  [sink finding opts]
  (let [r (try (open-card! sink (fc/card-request finding opts))
               (catch Throwable t {:err {:error :findings/card-open-failed :message (ex-message t)}}))]
    (if-let [id (get-in r [:ok :id])]
      {:card-id id}
      {:card-error (or (:err r) {:error :findings/card-open-failed :result (pr-str r)})})))

(defn- append-card-line
  "Append the sighting line to the card the finding already has. nil when it
   has none or the append worked, {:card-note {:note :findings/append-unsupported}}
   when the sink cannot append at all, else {:card-error err}."
  [sink card-id line]
  (when card-id
    (let [r (try (append-line! sink card-id line)
                 (catch Throwable t {:err {:error :findings/card-append-failed :message (ex-message t)}}))]
      (cond
        (:ok r) nil

        (= :findings/append-unsupported (get-in r [:err :error]))
        {:card-note {:note :findings/append-unsupported}}

        :else
        {:card-error (or (:err r) {:error :findings/card-append-failed :result (pr-str r)})}))))

;; =============================================================================
;; Per-fingerprint lock and read-your-writes memo
;; =============================================================================

(def ^:dynamic *lock-wait-ms*
  "How long, in ms, a report waits for its fingerprint's lock before it
   answers {:status :busy}. Rebind in tests; not a verb parameter."
  10000)

(def ^:dynamic *card-open-bound-ms*
  "Age, in ms, after which another caller may take over a card-opening mark
   (the opener is presumed hung or dead)."
  60000)

;; 64 stripes rather than one lock per fingerprint: the lock is no longer held
;; across the card sink, so sharing a stripe costs only store latency, and a
;; fixed array needs no cleanup (a per-fingerprint map grows with every
;; fingerprint ever seen and needs its own eviction, racing with holders).
(defonce ^:private lock-stripes
  (vec (repeatedly 64 #(ReentrantLock.))))

(defn- stripe
  "The lock guarding fingerprint (or entry id) K."
  ^ReentrantLock [k]
  (nth lock-stripes (mod (hash k) 64)))

(defn- with-lock
  "(F) under K's lock, or ::busy when the lock is not free within
   `*lock-wait-ms*`. The lock is released in a finally."
  [k f]
  (let [l (stripe k)]
    (if (.tryLock l (long *lock-wait-ms*) TimeUnit/MILLISECONDS)
      (try (f) (finally (.unlock l)))
      ::busy)))

(defmacro ^:private locked-or
  "BODY under K's lock (`with-lock`), or BUSY-ANSWER when the lock is not free
   within `*lock-wait-ms*`."
  [k busy-answer & body]
  `(let [r# (with-lock ~k (fn [] ~@body))]
     (if (= ::busy r#) ~busy-answer r#)))

(def memo-ttl-ms
  "How long, in ms, this process trusts its own last write of a finding over
   a store read. The production store reads at bounded staleness (seconds),
   so a fresh write is invisible to a read for a while; the memo covers that
   window."
  300000)

(def memo-retain-ms
  "The memo never evicts an entry younger than this (ms), nor one with a
   fresh opening mark. Correctness after a memo miss needs the store's read
   staleness to be shorter than this bound."
  60000)

(def memo-max
  "Size past which the memo evicts: expired entries first, then the oldest
   of those older than `memo-retain-ms`. When every entry is young the map
   grows past it rather than drop one."
  2048)

(def memo-hard-max
  "Absolute ceiling on the memo. Point 7 of the decision amendment
   20261203223457-4b97b135 says an entry whose remembered card is not yet
   linked is never evicted, and while the store refuses every link write
   nothing heals, so without a ceiling 5000 openings leave 5000 entries for
   ever (review round 4, N9). Past this size a pass drops the oldest unlinked
   entries anyway, loudly: each drop forgets a card id, so the next sighting
   of that fingerprint can open a SECOND card. That is the trade the ceiling
   buys, and it is logged rather than silent."
  (* 4 memo-max))

(defonce ^:private memo
  ;; fingerprint -> {:at ms :entry <entry as last written, with :id and :tags>
  ;;                 :card-id id-or-nil
  ;;                 :opening {:token t :at ms}-or-absent}
  ;; :at times are monotonic ms (System/nanoTime), see `now-ms`. A value is
  ;; normally a full entry, but a bare {:at ms} is legal: it is what
  ;; `ensure-at` leaves when a mark, a card id or a mark-clear reaches a
  ;; fingerprint the memo evicted meanwhile. Any shape without a numeric :at
  ;; is handled (`age-of`), never assumed.
  (atom {}))

(defn- reset-memo!
  "Forget every remembered write. Test-support."
  []
  (reset! memo {})
  nil)

(defn- now-ms
  "A monotonic clock in ms (System/nanoTime), or OPTS :now-fn in tests. Only
   differences of it mean anything."
  [opts]
  ((or (:now-fn opts) #(quot (System/nanoTime) 1000000))))

(defn- age-of
  "How old V is at NOW, V being a memo entry or an opening mark. An entry
   (or mark) with no numeric :at is treated as ANCIENT rather than crashing:
   such a shape is reachable, because a mark or a card id can be written onto
   a fingerprint whose memo entry was evicted in between, and `cap-memo` must
   survive whatever shape it is handed (review round 4, F1)."
  [v now]
  (let [at (:at v)]
    (if (number? at) (- now at) Long/MAX_VALUE)))

(defn- fresh-mark? [mark now]
  (and mark (< (age-of mark now) *card-open-bound-ms*)))

(defn- ensure-at
  "M with FP's entry present: an existing one keeps its own :at (a nil value
   counts as absent), a fingerprint the memo already forgot gets a fresh one
   at NOW. Every write that targets a :opening or a :card-id goes through
   this, or the forgotten fingerprint is re-created without :at and the next
   `cap-memo` pass dies on its age (review round 4, F1)."
  [m fp now]
  (if (some? (get m fp)) m (assoc m fp {:at now})))

(def memo-evict-interval-ms
  "Least time, in ms, between two eviction passes over the memo. The time of
   the last pass is kept as metadata on the memo map (:evicted-at)."
  1000)

(defn- card-linked?
  "True when ENTRY's tags (as this process last wrote them) hold the
   finding-card tag of CARD-ID, or when there is no CARD-ID."
  [entry card-id]
  (or (nil? card-id)
      (let [t (str "finding-card:" card-id)]
        (boolean (some #(= t (str %)) (:tags entry))))))

(defn- evictable?
  "An entry may be evicted unless it holds a fresh opening mark or a
   remembered card id that is not yet among its stored finding-card tags
   (decision amendment 20261203223457-4b97b135, point 7)."
  [v now]
  (and (not (fresh-mark? (:opening v) now))
       (not (and (:card-id v) (false? (:card-linked? v))))))

(defn- due-for-eviction?
  "Is another pass due at NOW, LAST-PASS being the previous pass time?

   A pass is due once `memo-evict-interval-ms` has passed, and also when the
   clock went BACKWARDS. Comparing a raw `(- now last-pass)` alone disabled
   eviction for ever after a backstep: the difference stays negative, so
   `(< diff interval)` keeps answering true (review round 4, N13). Production
   uses nanoTime and never steps back, but a test clock is a plain counter
   and easily does. A backstep also stamps the pass time back, so the gate is
   one second again from there.

   A difference of exactly zero is NOT due: many reports land inside one
   millisecond, and a frozen test clock would otherwise run a whole O(n)
   pass per report."
  [now last-pass]
  (let [since (- now last-pass)]
    (or (neg? since)
        (>= since memo-evict-interval-ms))))

(defn- cap-memo
  "M at most `memo-max` entries when it can be. Below `memo-hard-max` a pass
   runs only when M is over `memo-max` and a pass is due
   (`due-for-eviction?`; the last pass time is M's :evicted-at metadata).
   Past `memo-hard-max` a pass always runs, due or not: the interval gate
   throttles ordinary passes, never the ceiling. One pass over the map:
   entries past `memo-ttl-ms` go first, then the oldest of those older than
   `memo-retain-ms` (only these candidates are sorted).

   Past `memo-hard-max` a second stage drops the oldest REMAINING entries even
   when they are young, have a fresh opening mark or carry an unlinked card
   id, and logs what it dropped. Without it, a store that refuses every link
   write leaks the memo without bound (review round 4, N9; decision amendment
   20261204002711 point 2). The victims are taken in map order by age, so the
   entries that survive are the newest.

   KEEP, when given, is the fingerprint the caller writes in the same swap:
   no stage drops it, so a writer never loses the mark or card id it records.

   Every memo writer runs its write through this (`remember!`,
   `mark-opening!`, `with-card-id`, `clear-mark!`), so the ceiling holds after
   any write, including one that re-creates a fingerprint an eviction dropped
   (review 20261208234417-4dfad6cd, point 2).

   Ages come from `age-of`, never a raw `(- now (:at v))`, so no entry shape
   can crash a pass: an entry with no numeric :at (reachable when one was
   re-created by a mark or a card id after an eviction) counts as ancient and
   sorts oldest. A single NPE here used to wedge eviction for the rest of the
   process, because it aborts the swap! in `remember!` and so every later
   `record!` (review round 4, F1)."
  ([m now] (cap-memo m now nil))
  ([m now keep]
   (let [last-pass (:evicted-at (meta m))
         size      (count m)]
     (if (and (<= size memo-hard-max)
              (or (<= size memo-max)
                  (and last-pass (not (due-for-eviction? now last-pass)))))
       m
       (let [excess (- size memo-max)
             [expired old]
             (reduce-kv (fn [[ex ol] k v]
                          (let [age (age-of v now)]
                            (cond
                              (= k keep)               [ex ol]
                              (not (evictable? v now)) [ex ol]
                              (>= age memo-ttl-ms)     [(conj! ex k) ol]
                              (>= age memo-retain-ms)  [ex (conj! ol [age k])]
                              :else                    [ex ol])))
                        [(transient []) (transient [])]
                        m)
             expired (persistent! expired)
             old     (persistent! old)
             ;; stage 1: the ordinary victims, enough to get back to memo-max
             chosen  (if (>= (count expired) excess)
                       (subvec expired 0 excess)
                       (into expired (->> old
                                          (sort-by (comp - first))
                                          (take (- excess (count expired)))
                                          (map second))))
             ;; stage 2: past the hard ceiling, make up whatever stage 1 could
             ;; not reach with the oldest LEFT OVER, whatever `evictable?` says,
             ;; so the map returns to memo-max and cannot leak (N9). Without
             ;; this, a store refusing every link makes every entry
             ;; non-evictable, and each pass could only drop the few that
             ;; happen to be unmarked -- the map still grew ~one per report.
             over    (- size memo-hard-max)
             taken   (set chosen)
             extra   (when (pos? over)
                       (->> m
                            ;; oldest first, by AGE so a dateless entry sorts
                            ;; as the oldest instead of comparing a nil
                            (sort-by (fn [[_ v]] (- (age-of v now))))
                            (remove (fn [[k _]] (or (= k keep) (contains? taken k))))
                            (map key)
                            (take (- excess (count chosen)))))
             victims (into chosen extra)]
         (when (pos? over)
           (log/warn "findings: memo past its hard ceiling (" size " > " memo-hard-max
                     "), dropped" (count victims)
                     "entries; a dropped entry whose card was never linked lets the next sighting of it open a second card"))
         (with-meta (persistent! (reduce dissoc! (transient m) victims))
           (assoc (meta m) :evicted-at now)))))))

(defn- remember!
  "Record ENTRY (as just written) and CARD-ID for FP at time NOW.
   :card-linked? says whether ENTRY's tags hold the remembered card's tag;
   `cap-memo` never evicts an entry where it is false."
  [fp now entry card-id]
  (swap! memo (fn [m]
                (let [old (get m fp)
                      cid (or card-id (:card-id old))]
                  (cap-memo (assoc m fp (cond-> {:at now :entry entry
                                                 :card-id cid
                                                 :card-linked? (card-linked? entry cid)}
                                          (:opening old) (assoc :opening (:opening old))))
                            now fp))))
  nil)

(defn- mark-opening!
  "Put the card-opening mark {:token TOKEN :at NOW} on FP's memo entry.
   Called under FP's lock, after the entry was remembered.

   The entry itself is created at NOW when the lock-stripe wait outlasted an
   eviction that dropped FP, so the mark never lands on a dateless entry:
   `assoc-in` alone would make `{fp {:opening {..}}}` with no :at, and every
   later age of it (in `cap-memo`, `current`, the opening bound) would be
   computed from nil (review round 4, F1). The write goes through `cap-memo`
   keeping FP, so a re-created entry cannot take the memo past its ceiling."
  [fp now token]
  (swap! memo (fn [m] (cap-memo (assoc-in (ensure-at m fp now) [fp :opening] {:token token :at now})
                                now fp)))
  nil)

(defn- with-card-id
  "M with FP's entry recording CARD-ID and :card-linked? LINKED?. A
   fingerprint the memo forgot in the card-open window (an eviction past
   `memo-hard-max` drops even a marked entry) is re-created at NOW with no
   :entry: the card id still stands and the next `cap-memo` pass can age it
   (review round 4, F1). The result goes through `cap-memo` keeping FP, so a
   re-created entry cannot take the memo past its ceiling."
  [m fp now card-id linked?]
  (cap-memo (assoc (ensure-at m fp now) fp
                   (assoc (get m fp {:at now}) :card-id card-id :card-linked? linked?))
            now fp))

(defn- remember-card!
  "Record that FP has the card CARD-ID, ONLY while the opening mark is
   TOKEN's (an atomic swap): the first thing done after the sink answers, so
   a failed link write cannot lead to a second card. The entry is marked
   :card-linked? false until the link write lands, so `cap-memo` keeps it.
   True when it applied."
  [fp now token card-id]
  (let [[old _] (swap-vals! memo (fn [m]
                                   (if (= token (get-in m [fp :opening :token]))
                                     (with-card-id m fp now card-id
                                                   (card-linked? (get-in m [fp :entry]) card-id))
                                     m)))]
    (= token (get-in old [fp :opening :token]))))

(defn- clear-mark!
  "Drop FP's opening mark when it is still TOKEN's. The entry is re-created
   at NOW when the memo forgot it, so the removal never leaves a bare nil
   under FP (review round 4, F1); the write goes through `cap-memo` keeping
   FP, like every memo writer."
  [fp now token]
  (swap! memo (fn [m]
                (if (= token (get-in m [fp :opening :token]))
                  (cap-memo (update (ensure-at m fp now) fp dissoc :opening) now fp)
                  m)))
  nil)

(defn- card-of [entry]
  (fc/tag-value (mapv str (:tags entry)) :card))

(defn- current
  "The current state of the finding FP, read under its lock:
   {:entry e-or-nil :card-id id-or-nil} or {:failure ..}. A memo entry younger
   than `memo-ttl-ms` wins; otherwise the store is read BY ID
   (`fc/entry-id`). A card id this process remembers is kept even when the
   memo entry itself is too old to trust. :opening is the card-opening mark
   of the memo entry, if any."
  [store fp now]
  (let [m (get @memo fp)
        mark (:opening m)]
    (if (and m (:entry m) (< (age-of m now) memo-ttl-ms))
      {:entry (:entry m) :card-id (or (:card-id m) (card-of (:entry m))) :opening mark}
      (let [r (ports/get-entry store (fc/entry-id fp))]
        (cond
          (read-failure r) {:failure (read-failure r)}
          (nil? r)         {:entry nil :card-id (:card-id m) :opening mark}
          (map? r)         {:entry r :card-id (or (card-of r) (:card-id m)) :opening mark}
          :else            {:failure {:error :unexpected-read :result (pr-str r)}})))))

(defn- with-card-tag [tags card-id]
  (let [t (str "finding-card:" card-id)]
    (if (some #{t} tags) (vec tags) (conj (vec tags) t))))

(defn- restore-interrupt!
  "When T is an InterruptedException, set the current thread's interrupt
   flag again (the throw cleared it), so a caught interrupt is not lost."
  [t]
  (when (instance? InterruptedException t)
    (.interrupt (Thread/currentThread))))

(defn- link-card!
  "Phase 2, second half: under FP's lock, re-read through `current`, ADD the
   card tag to the CURRENT tags and write. A busy lock, a failed read, an
   absent entry, a refused write or a throw answers
   {:card-error {:error :findings/card-link-failed ..}}; the card id is
   already remembered (and its memo entry is kept until linked), so the next
   sighting writes the tag and no second card follows. An interrupt during
   the lock wait keeps the thread's interrupt flag. nil when linked."
  [store fp card-id opts]
  (let [r (try
            (with-lock fp
              #(let [{:keys [entry failure]} (current store fp (now-ms opts))
                     tags (when entry (with-card-tag (mapv str (:tags entry)) card-id))
                     res  (when entry (ports/update-entry! store (:id entry) {:tags tags}))]
                 (if (and entry (written? res))
                   (do (remember! fp (now-ms opts) (assoc entry :tags tags) card-id) nil)
                   (cond-> {:error :findings/card-link-failed}
                     failure      (assoc :read failure)
                     (nil? entry) (assoc :entry :absent)
                     entry        (assoc :result (pr-str res))))))
            (catch Throwable t
              (restore-interrupt! t)
              {:error :findings/card-link-failed :message (ex-message t)}))]
    (cond
      (= ::busy r) {:card-error {:error :findings/card-link-failed :busy true}}
      r            {:card-error r})))

(defn- adopt-card!
  "Make CARD-ID the finding FP's card after the opening mark was taken over:
   called only after `remember-card!` already answered false, so the mark is
   provably no longer TOKEN's (the taker replaced it, or the taker's finally
   cleared it, or an eviction dropped the whole entry -- which is why the
   entry is re-created at NOW). TOKEN itself is therefore not needed to
   update the memo directly instead of through `remember-card!`: the id is
   recorded, marked unlinked, then linked under the lock, exactly as the
   normal path does. Answers like `link-card!`: nil when linked,
   {:card-error ..} otherwise; the card id stands either way, so a failed
   link is healed by the next sighting and never opens a second card."
  [store fp card-id opts _token]
  (swap! memo (fn [m] (with-card-id m fp (now-ms opts) card-id false)))
  (link-card! store fp card-id opts))

(defn- open-and-link!
  "Phase 2, with NO lock held: call the sink; on a card id, FIRST remember it
   (only while the opening mark is TOKEN's), THEN link it (`link-card!`). The
   mark is cleared in a finally, so a sink failure lets a later sighting
   retry.

   When the mark was taken over meanwhile (this sink was slower than
   `*card-open-bound-ms*`), the taker's card is the finding's card, and this
   late card is normally neither linked nor remembered: the answer names it
   and the current card under
   {:card-error {:error :findings/card-open-superseded :card-id late
   :current id-or-nil}}.

   UNLESS there is no current card. That is the taker whose own sink failed:
   it superseded this opener, remembered nothing and left its card open to a
   retry, so nobody would ever adopt this one. Rather than orphan it, ADOPT
   it (`adopt-card!`: link it and remember it), and mark the answer
   :current nil with :adopted? true so it tells the truth about who owns the
   card now (review round 4, N12; decision amendment 20261204002711, point
   3). A later sighting then answers the adopted card. Answers
   {:card-id ..}, {:card-error ..} or both."
  [store sink finding opts fp token]
  (try
    (let [{:keys [card-id card-error]} (open-card sink finding opts)]
      (cond
        (not card-id)
        {:card-error card-error}

        (remember-card! fp (now-ms opts) token card-id)
        (merge {:card-id card-id} (link-card! store fp card-id opts))

        (get-in @memo [fp :card-id])
        {:card-id    card-id
         :card-error {:error   :findings/card-open-superseded
                      :card-id card-id
                      :current (get-in @memo [fp :card-id])}}

        :else
        (merge {:card-id card-id
                :card-error {:error :findings/card-open-superseded
                             :card-id card-id
                             :current nil
                             :adopted? true}}
               (adopt-card! store fp card-id opts token))))
    (finally (clear-mark! fp (now-ms opts) token))))

(defn- added?
  "An add that answers an id, or a queue acknowledgement (accepted for
   replay), counts as written."
  [res]
  (or (string? res) (contract/queued? res)))

(defn- claim-card-open
  "Phase 1, under FP's lock, after the entry was remembered: {:token t} when
   this caller must open the card (no mark, or a mark older than
   `*card-open-bound-ms*`, which is taken over), else {:card-opening? true}
   when another caller's fresh mark says the card is being opened."
  [fp mark now]
  (if (fresh-mark? mark now)
    {:card-opening? true}
    (let [token (str (random-uuid))]
      (mark-opening! fp now token)
      {:token token})))

(defn- open-finding!
  "Phase 1 of a first report of FP, under its lock: write the entry under its
   deterministic id, remember it and claim the card opening. Answers
   {:answer .. :token t-or-nil}; the card is opened after the lock is
   released."
  [store finding opts fp mark]
  (let [entry (assoc (fc/finding->entry finding opts) :id (fc/entry-id fp))
        res   (ports/add-entry! store entry)]
    (if-not (added? res)
      {:answer {:status :not-written :fingerprint fp :result res}}
      (let [entry (cond-> entry (string? res) (assoc :id res))
            now   (now-ms opts)
            _     (remember! fp now entry nil)
            {:keys [token card-opening?]} (claim-card-open fp mark now)]
        {:answer (cond-> {:status :opened :finding-id (:id entry) :fingerprint fp :count 1}
                   card-opening? (assoc :card-opening? true))
         :token  token}))))

(defn- sight-finding!
  "Phase 1 of a later report of FP, under its lock: merge the sighting into
   the CURRENT tags, write, check. A finding with a card answers the line to
   append (:append, done after the lock); one with no card claims the card
   opening (:token) unless another caller's fresh mark holds it. A refused
   write answers :not-written and leaves the memo unchanged."
  [store finding opts fp entry card-id mark]
  (let [old-tags (mapv str (:tags entry))
        tags     (cond-> (fc/merge-sighting old-tags finding)
                   card-id (with-card-tag card-id))
        n        (fc/sighting-count tags)
        res      (ports/update-entry! store (:id entry) {:tags tags})]
    (if-not (written? res)
      {:answer {:status :not-written :finding-id (:id entry) :fingerprint fp :result res}}
      (let [now  (now-ms opts)
            _    (remember! fp now (assoc entry :tags tags) card-id)
            base {:status :sighted :finding-id (:id entry) :fingerprint fp
                  :count n :card-id card-id
                  :regression? (:regression? (fc/decide old-tags))}]
        (if card-id
          {:answer base :append [card-id (fc/sighting-line finding n)]}
          (let [{:keys [token card-opening?]} (claim-card-open fp mark now)]
            {:answer (cond-> base card-opening? (assoc :card-opening? true))
             :token  token}))))))

;; =============================================================================
;; Boundary
;; =============================================================================

(defn record!
  "Report FINDING. A new fingerprint is written as a fresh entry under the
   deterministic id `fc/entry-id` and opens ONE kanban card through SINK; a
   fingerprint already stored gains a sighting (count + 1, the new run tag)
   and one line on its card. A sighting of a finding with no card yet tries
   once to open it.

   Phase 1 holds the lock of the fingerprint's stripe (a bounded tryLock,
   `*lock-wait-ms*`): it reads the current state through the read-your-writes
   memo, writes the entry and, when a card must be opened, marks the
   fingerprint as opening. The card sink is then called with NO lock held;
   phase 2 remembers the card id and links it under the lock again. See the
   namespace docstring for what this does not cover.

   {:status :busy :fingerprint fp} when the lock was not free within
   `*lock-wait-ms*`: nothing was written, retry later. :card-opening? true
   when another caller is opening this finding's card right now: this call
   opens none.

   Returns {:status :opened|:sighted :finding-id .. :fingerprint .. :card-id ..
   :count ..}, or {:status :invalid :errors ..} when FINDING is not a
   TestFinding, {:status :not-written :result ..} when the store refused the
   write, {:status :store-unavailable ..} when the read failed: a failed read
   is not 'no such finding yet', so nothing is written. A card that could not
   be opened or linked is reported as :card-error, a sink that cannot append
   a line as :card-note; the finding itself is still recorded.

   OPTS: :directory and :project-id (for the card and the entry), :now-fn
   (monotonic clock in ms; default System/nanoTime in ms)."
  ([store sink finding] (record! store sink finding {}))
  ([store sink finding opts]
   (if-let [errors (fc/finding-errors finding)]
     {:status :invalid :errors errors}
     (let [fp (fc/fingerprint finding)
           phase1 (with-lock fp
                    #(let [{:keys [entry card-id failure opening]} (current store fp (now-ms opts))]
                       (cond
                         failure {:answer (assoc (unavailable :fingerprint failure) :fingerprint fp)}
                         entry   (sight-finding! store finding opts fp entry card-id opening)
                         :else   (open-finding! store finding opts fp opening))))]
       (if (= ::busy phase1)
         {:status :busy :fingerprint fp}
         (let [{:keys [answer token append]} phase1]
           (cond
             token  (merge answer (open-and-link! store sink finding opts fp token))
             append (merge answer (apply append-card-line sink append))
             :else  answer)))))))

(defn- id->fingerprint
  "The fingerprint inside a deterministic entry ID (finding-<12 hex>), or nil."
  [id]
  (when (string? id)
    (second (re-matches #"finding-([0-9a-f]{12})" id))))

(defn resolve!
  "Resolve a finding by ID through the store port. Only its tags change. A
   fixed resolution without :introduced-at, :prevented-by, :ref and :branch
   is refused before any write. A failed read answers
   {:status :store-unavailable}. A deterministic id (finding-<fingerprint>)
   is read through the memo under the fingerprint's lock, as record! does.
   resolve! serialises with record! ONLY for such finding-<fp> ids; any other
   id is locked by itself and is not ordered against record!.
   {:status :busy :id id} when the lock was not free within `*lock-wait-ms*`
   (nothing written, retry later). OPTS: :now-fn."
  ([store id request] (resolve! store id request {}))
  ([store id request opts]
   (let [checked (fc/resolve-check request)]
     (if (= :invalid (:status checked))
       checked
       (let [fp (id->fingerprint id)]
         (locked-or (or fp id) {:status :busy :id id}
           (let [{:keys [entry failure card-id]}
                 (if fp
                   (current store fp (now-ms opts))
                   (let [r (ports/get-entry store id)]
                     (if-let [f (read-failure r)] {:failure f} {:entry r})))]
             (cond
               failure
               (assoc (unavailable :entry failure) :id id)

               (nil? entry)
               {:status :invalid :errors {:id ["finding entry not found"]}}

               (not= fc/entry-type (some-> (:type entry) name))
               {:status :invalid :errors {:id ["must identify a finding entry"]}}

               :else
               (let [transition (fc/resolve-tags (mapv str (:tags entry)) request)]
                 (if (= :invalid (:status transition))
                   transition
                   (let [written (ports/update-entry! store id {:tags (:tags transition)})]
                     (if (written? written)
                       (do (when fp
                             (remember! fp (now-ms opts) (assoc entry :tags (:tags transition)) card-id))
                           (cond-> {:status :resolved :id id :resolution (:resolution request)}
                             (:introduced-at request) (assoc :introduced-at (:introduced-at request))
                             (:prevented-by request)  (assoc :prevented-by (:prevented-by request))))
                       {:status :not-written :id id :result written}))))))))))))

;; =============================================================================
;; Facade
;; =============================================================================

(defn active-store
  "The active memory store, or nil when none is configured."
  []
  (when (registry/store-set?) (registry/get-store)))

(defn list-open
  "Up to N open findings, most sighted first, with the count per
   [introduced-at detected-at] pair over every finding read:
   {:status :ok :rows [Summary ..] :pairs {..}}, or {:status :store-unavailable ..}
   when the read failed (never zero findings), {:status :no-store}.
   FILTERS may carry :run, :source (strings or keywords)."
  ([store n] (list-open store n {}))
  ([store n {:keys [run source]}]
   (if-not store
     {:status :no-store}
     (let [tags (cond-> ["finding-status:open"]
                  run    (conj (str "run:" run))
                  source (conj (str "source:" (name source))))
           r    (ports/query-entries store {:type fc/entry-type :tags tags :limit 200})]
       (if-let [failure (or (read-failure r)
                            (when-not (and (sequential? r) (every? map? r))
                              {:error :unexpected-read :result (pr-str r)}))]
         (unavailable :open-findings failure)
         (let [all (->> r (map fc/entry->summary) fc/rank-summaries vec)]
           {:status :ok
            :rows   (vec (take n all))
            :pairs  (fc/pair-counts all)}))))))
