(ns hive-knowledge.catchup.piggyback
  "Categorized catchup piggyback channel.

   Stores enrichment results (synthesis, kg-insights, context)
   for delivery via separate delimiter blocks on subsequent tool calls.
   Owned by hive-knowledge; drained by hive-mcp via extension registry."
  (:require [taoensso.timbre :as log]
            [hive-dsl.context.identity :as ctx-id]
            [hive-knowledge.catchup.piggyback-rank :as rank]
            [malli.core :as m]))

(defonce ^{:doc "Categorized catchup blocks keyed by caller-id-key (session-scoped).
  Value: {:synthesis \"...\" :kg-insights \"...\" :context \"...\"}"}
  buffers
  (atom {}))

(def ^:const ^:private buffer-ttl-ms
  "Auto-expire buffers after 10 minutes (catchup data is ephemeral)."
  600000)

(defn sweep-and-enqueue
  "Expire abandoned caller buffers, then merge new blocks in one atomic update.
   `now` is a clock reading supplied by the caller; entries exactly at the TTL
   boundary remain live, matching drain!'s strict expiry check.

   opts may carry :private? true when the enqueuer's view of memory is private
   to it. The flag is STICKY on the buffer: once private, the buffer stays
   private even after a later non-private enqueue (mirrors
   hive-mcp.channel.memory-piggyback's contract)."
  ([entries buffer-key blocks-map now] (sweep-and-enqueue entries buffer-key blocks-map now nil))
  ([entries buffer-key blocks-map now opts]
   (let [live (into {}
                    (remove (fn [[_ entry]]
                              (> (- now (:enqueued-at entry 0)) buffer-ttl-ms)))
                    entries)
         existing (get live buffer-key)
         private? (boolean (or (:private? opts) (:private? existing)))]
     (assoc live buffer-key
            (cond-> {:blocks (merge (:blocks existing) blocks-map)
                     :enqueued-at now}
              private? (assoc :private? true))))))

(defn enqueue!
  "Enqueue categorized catchup blocks for piggyback delivery.
   blocks-map is a map of {category-kw content-string}.
   Merges into any existing blocks for the same caller session,
   allowing incremental enqueue (fast blocks first, slow blocks later).
   Session-scoped: keyed by caller-id only (no project dimension).

   opts may carry :private? true when the enqueuer's view of memory is private
   to it; the flag is sticky on the buffer (see sweep-and-enqueue)."
  ([caller-id blocks-map] (enqueue! caller-id blocks-map nil))
  ([caller-id blocks-map opts]
   (let [buffer-key (ctx-id/caller-id-key (ctx-id/parse-caller-id caller-id))]
     (when (seq blocks-map)
       (swap! buffers sweep-and-enqueue buffer-key blocks-map
              (System/currentTimeMillis) opts)
       (log/info "catchup-piggyback: enqueued" (count blocks-map) "blocks for" buffer-key
                 "categories:" (keys blocks-map)
                 (when (:private? opts) "(private)"))))))

(defn drain!
  "Drain pending enrichment blocks for a caller session.

   Returns a map of {category content}, or nil when nothing is pending.

   The 1-arity is one-shot and unchanged: it drains every buffered block in a
   single call. The 2-arity takes the per-request ctx
   `{:tool-name :cues :caller-id}` and delivers only a `rank/select` budget
   worth, ordered by how well each block matches THIS call's cues; whatever
   does not fit stays buffered for a later call instead of riding the earliest
   and most expensive turn.

   The buffer also carries `:offers`, a per-category count of drains that
   passed a block over. `rank/select` reads it to decide when a block has
   waited long enough to ride without a cue match, and returns the advanced
   count, which is written back with the deferred blocks. Without this the cue
   gate would be permanent and a block no call ever cues would never arrive.

   A host that owns a hard response ceiling adds `:strict? true` and `:ceiling`
   to ctx. The budget is then costed on the wire (delimiters included) and an
   oversized candidate is deferred, left in the buffer, until a response with
   room asks again; only a candidate larger than `:ceiling` rides alone. See
   `rank/select`.

   `ctx` nil is byte-identical to the 1-arity, in both the returned map and the
   buffer written back."
  ([caller-id] (drain! caller-id nil))
  ([caller-id ctx]
   (let [buffer-key (ctx-id/caller-id-key (ctx-id/parse-caller-id caller-id))
         entry (get @buffers buffer-key)]
     (when entry
       (let [age-ms (- (System/currentTimeMillis) (:enqueued-at entry 0))]
         (if (> age-ms buffer-ttl-ms)
           (do (swap! buffers dissoc buffer-key)
               (log/debug "catchup-piggyback: expired buffer for" buffer-key)
               nil)
           (let [blocks (:blocks entry)]
             (if (nil? ctx)
               (do (swap! buffers dissoc buffer-key)
                   (log/info "catchup-piggyback: drained" (count blocks)
                             "blocks for" buffer-key)
                   blocks)
               (let [split (rank/select blocks {:cues (:cues ctx)
                                                :char-budget (:char-budget ctx)
                                                :strict? (:strict? ctx)
                                                :ceiling (:ceiling ctx)
                                                :offers (:offers entry)})
                     delivered (:deliver split)
                     deferred (:defer split)]
                 (if (seq deferred)
                   (swap! buffers assoc buffer-key
                          (assoc entry :blocks deferred :offers (:offers split)))
                   (swap! buffers dissoc buffer-key))
                 (log/info "catchup-piggyback: drained" (count delivered) "of"
                           (count blocks) "blocks for" buffer-key
                           "- deferred" (count deferred)
                           "categories:" (keys delivered))
                 (when (seq delivered) delivered))))))))))

(defn reset-all!
  "Reset all buffers. For testing."
  []
  (reset! buffers {}))

;; =============================================================================
;; Contracts
;; =============================================================================

(def BufferEntry
  "One caller's buffer: its blocks, the enqueue clock reading, and the
   per-category offer counts a ranked drain writes back."
  [:map
   [:blocks [:maybe rank/BlocksMap]]
   [:enqueued-at {:optional true} [:int {:min 0}]]
   [:offers {:optional true} [:maybe [:map-of :keyword nat-int?]]]])

(def ^:private BufferKey [:string {:gen/elements ["coordinator" "ling-a" "ling-b"]}])

(def ^:private Buffers [:map-of {:gen/max 3} BufferKey BufferEntry])

(def DrainCtx
  "Per-request ctx for the ranked drain; see `drain!`."
  [:maybe
   [:map
    [:tool-name {:optional true} [:maybe :string]]
    [:cues {:optional true} [:maybe [:or [:sequential :any] [:set :any]]]]
    [:caller-id {:optional true} :any]
    [:char-budget {:optional true} [:maybe rank/Budget]]
    [:strict? {:optional true} [:maybe :boolean]]
    [:ceiling {:optional true} [:maybe pos-int?]]]])

(m/=> sweep-and-enqueue
      [:function
       [:=> [:cat Buffers BufferKey rank/BlocksMap [:int {:min 0}]] Buffers]
       [:=> [:cat Buffers BufferKey rank/BlocksMap [:int {:min 0}] [:maybe [:map [:private? {:optional true} [:maybe :boolean]]]]] Buffers]])
(m/=> enqueue!
      [:function
       [:=> [:cat [:maybe :string] [:maybe rank/BlocksMap]] :nil]
       [:=> [:cat [:maybe :string] [:maybe rank/BlocksMap] [:maybe [:map [:private? {:optional true} [:maybe :boolean]]]]] :nil]])
(m/=> drain!
      [:function
       [:=> [:cat [:maybe :string]] [:maybe rank/BlocksMap]]
       [:=> [:cat [:maybe :string] DrainCtx] [:maybe rank/BlocksMap]]])
;; reset-all! returns the new (empty) buffers map that reset! installed.
(m/=> reset-all! [:=> [:cat] [:map-of {:max 0} :any :any]])
