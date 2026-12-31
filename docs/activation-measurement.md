# Activation and drain measurement

`hive-knowledge.activation.measurement/report` is a **pure offline report** over a
frozen capture. It has no store, host, clock, or ledger dependency and never
resets a ledger. The tests use synthetic shapes only; they are not live traffic
measurements or grounds for changing the default rules.

## Frozen input and output

All input groups are optional; an omitted group is empty.

```clojure
(require '[hive-knowledge.activation.measurement :as measurement])

(measurement/report
 {:frontier-rows   frozen-frontier-conversion-rows
  :drain-rows      frozen-drain-shelf-rows
  :commitment-rows frozen-per-drain-commitment-rows
  :rendered        {:pins      [captured-pin-payload-string ...]
                    :proposals [captured-proposal-block-string ...]}})
```

The result contains only aggregates:

- `:frontier`: offered-entry `:observations`, total `:offers`, `:measurable`,
  `:unknown`, `:converted`, and `:rate`. The denominator is measurable entries,
  not all offered entries. Empty and wholly unknown populations have a nil rate.
- `:drain`: shelf-entry observations, offers, deliveries, and
  `:offer-per-delivery`; separately, aggregates over retained commitment rows.
- `:wire`: independent pin and proposal observation counts, total characters,
  mean characters, and maximum characters.

The reporter counts each captured rendered string itself, including its block
delimiters and newlines. It neither serializes a replacement payload nor
estimates characters from ids or titles. Payload text is not copied to the
result. Counts are JVM/Clojure character counts, not UTF-8 bytes or estimated
tokens.

**Access-delta conversion is an upper bound on the frontier's causal
contribution, not a causal measurement.** A read caused by anything else also
increases access. Drain offers and deliveries are delivery/shelf observations,
not frontier conversions. Drain shelf access defaults to zero when its lookup
cannot answer, so do not interpret those shelf scores as proof that an entry is
unread. A low frontier conversion rate alone cannot distinguish an irrelevant
ring, uninformative titles, and a rule firing on the wrong cue.

## Capture the existing reports before retention expires

Run the capture where the two serving ledgers are already loaded. Do not call
`activation.telemetry/reset!`, `drain-telemetry/reset!`, or restart a host to
manufacture a window. The offline reporter does not perform these calls.

In hive-knowledge:

```clojure
(require '[hive-knowledge.activation.telemetry :as frontier])
(frontier/snapshot)                                  ; frozen ledger rows
(frontier/conversion-report (frontier/store-access-lookup))
; ^ frozen rows for :frontier-rows; access-at-first-offer and access-now
(frontier/summary (frontier/store-access-lookup))     ; existing standalone summary
```

In hive-mcp:

```clojure
(require '[hive-mcp.channel.drain-telemetry :as drain])
(drain/snapshot)                                     ; frozen ledger rows
(drain/shelf-report (drain/store-lookup))             ; frozen :drain-rows
(drain/summary)                                      ; existing standalone summary
(drain/commitment-log)                               ; frozen :commitment-rows
(drain/commitment-summary)                           ; existing standalone summary
```

Capture the report rows as immutable values at one boundary. Calling a report
later joins the current in-memory offers against access counts at that later
time, so it is a new observation, not a frozen window. The reporter consumes
the returned report rows; ledger snapshots and standalone summaries are useful
for retention/capture audits but are not additional reporter inputs.

The frontier and drain id ledgers each retain at most 4000 ids for 12 hours,
with LRU eviction. The drain commitment log retains only the most recent 200
drains. Capture before these limits expire or evict observations, and record
that the result is bounded by retention rather than necessarily covering the
whole window. The activation block stash is not a measurement ledger.

## Capture rendered wire costs

The existing ledgers do not retain complete rendered pin/proposal strings. A
traffic capture must collect those strings at the host's existing response
assembly/render seam, after projection and final serialization, without
re-running activation or draining the one-shot frontier stash. Keep the two
channels separate. This slice adds no host hook and does not reconstruct or
estimate missing payloads.

The frontier block is `hive-knowledge.activation.block/emitter`, rendered by
the host under `---FRONTIER---`. Pin payloads are the rendered MEMORY result;
capture the corresponding rendered result, not a pre-budget candidate batch or
an in-memory proposal containing the private `:access` baseline. A capture with
no rendered strings must honestly report zero cost observations, not infer
cost from other rows.

For a real-traffic follow-up, keep raw captures private. Record loaded versions,
window start/end, capture limits, and aggregate results under
`docs/measurements/`. Omit memory bodies, titles, ids, callers, and rendered
payload strings from published reports. Test fixtures must remain clearly
labelled as synthetic and must not be presented as traffic.

## Focused verification

From hive-knowledge:

```sh
hive-clj -J-Xmx2g -M:test -m kaocha.runner \
  --focus hive-knowledge.activation.measurement-test
```
