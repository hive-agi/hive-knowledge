;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.memory-source
  "MemoryRuleSource — the `IGuardRuleSource` that reads rules off the hive
   memory entries that STATE them.

   SERIALIZATION. A rule rides inside the entry whose prose is its definition,
   as a fenced EDN block:

       ```guard-rule
       {:rule/id      :guard/no-ai-attribution
        :rule/phases  #{:pre-tool}
        :rule/match   {...}
        :rule/verdict :deny
        :rule/reason  \"...\"}
       ```

   One entry, not two: the axiom's prose stays the definition and the block is
   its executable projection, so editing the axiom is what changes what fires.
   An entry carrying no block is not a rule and is skipped in silence — the tag
   is an invitation to look, not an assertion that a rule is there.

   CITATIONS ARE AUTOMATIC. A rule that names no `:rule/citations` inherits the
   id of the entry it was read from, so a deny always points back at the entry
   that justifies it without the author restating it.

   READ PATH. The memory CRUD surface is reached by `requiring-resolve` at call
   time, so this stays a loadable leaf. Every rule is gated through
   `guard-rule`; a malformed block is DROPPED with a warning rather than
   admitted, because a rule that cannot be validated is one that cannot be
   trusted to fire correctly. A backend outage THROWS
   `{:error :guard/source-unavailable}` — per the port contract, an unreadable
   source is not an empty one and must not silently disarm every rule it holds."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [hive-spi.guard.ports :as gp]
            [hive-spi.guard.rule :as gr]
            [taoensso.timbre :as log]
            [malli.core :as m]))

(def ^:const rule-tag
  "The tag that marks a memory entry as carrying a guard rule."
  "guard-rule")

(def ^:private ^:const default-limit
  "Fetch ceiling for one rule load, counted in ENTRIES (one entry may carry
   several rules). Measured 2026-10-26: 94 guard-rule entries, 178 rules.
   Kept well above that; `query-rule-entries` warns when an answer fills it."
  1000)

(def ^:private fence-re
  #"(?s)```guard-rule\s*\n(.*?)```")

(defn extract-rule-edn
  "The EDN text of the first ```guard-rule fenced block in `content`, or nil.
   Pure; never throws."
  [content]
  (when (string? content)
    (some-> (re-find fence-re content) second str/trim not-empty)))

(m/=> extract-rule-edn [:=> [:cat :any] [:maybe :string]])

(def ^:const permanent-duration
  "The only duration a guard-rule entry may carry. A rule whose entry expires
   is a rule that silently stops firing."
  "permanent")

(defn- tag-strings
  "Tags as they reach a write (vector, set, JSON-array string, single string,
   nil) -> set of strings. Never throws."
  [tags]
  (cond
    (nil? tags)  #{}
    (coll? tags) (set (map str tags))
    (and (string? tags) (str/starts-with? (str/trim tags) "["))
    (let [parsed (try (edn/read-string tags) (catch Exception _ nil))]
      (if (sequential? parsed) (set (map str parsed)) #{tags}))
    (string? tags) #{tags}
    :else        #{}))

(defn guard-rule-entry?
  "True when an entry (or write params) carries a guard rule: it is tagged
   `rule-tag`, OR its content holds a ```guard-rule fenced block. Either alone
   is enough — the tag is how rules are found, the block is what fires. Pure."
  [{:keys [content tags]}]
  (boolean
   (or (contains? (tag-strings tags) rule-tag)
       (extract-rule-edn content))))

(m/=> guard-rule-entry? [:=> [:cat [:map {:closed false}]] :boolean])

(defn- duration-name [d]
  (cond
    (keyword? d) (name d)
    (string? d)  (str/trim d)
    :else        nil))

(defn pin-duration
  "Write params -> the same params with `:duration` forced to permanent when
   `entry` (default: the params themselves) is a guard-rule entry; untouched
   otherwise.

   FORCE, not refuse: forcing loses nothing and spares every rule author a
   retry. When the caller explicitly asked for another duration the params
   also carry `:guard/duration-pinned {:requested d}` so the boundary can say
   so — and must strip it before forwarding. Pure."
  ([params] (pin-duration params params))
  ([params entry]
   (if-not (guard-rule-entry? entry)
     params
     (let [requested (duration-name (:duration params))]
       (cond-> (assoc params :duration permanent-duration)
         (and (some? requested)
              (not (str/blank? requested))
              (not= permanent-duration requested))
         (assoc :guard/duration-pinned {:requested requested}))))))

(m/=> pin-duration [:function
                    [:=> [:cat [:map {:closed false}]] [:map {:closed false}]]
                    [:=> [:cat [:map {:closed false}] [:map {:closed false}]] [:map {:closed false}]]])

(defn expiring-rule-entry?
  "True when `entry` carries a guard rule AND a non-blank :expires — a rule
   that will disarm itself. Pure."
  [{:keys [expires] :as entry}]
  (and (guard-rule-entry? entry)
       (some? expires)
       (not (str/blank? (str expires)))))

(m/=> expiring-rule-entry? [:=> [:cat [:map {:closed false}]] :boolean])

(defn parse-rules
  "Parse one memory entry into a vector of validated GuardRules (possibly empty).

   The fenced block holds either ONE rule map or a VECTOR of them: an axiom
   often projects to several rules (staging hygiene forbids both `add -A` and
   `commit -a`), and splitting those across entries would put the definition
   in two places again.

   A rule naming no `:rule/citations` inherits the entry id, so a deny points
   back at the entry that justifies it. Returns [] when the entry carries no
   block. Returns [] AND logs when a block is present but unreadable or
   non-conformant — a malformed rule is dropped, never admitted."
  [{:keys [id content]}]
  (if-let [edn-text (extract-rule-edn content)]
    (try
      (let [raw   (edn/read-string edn-text)
            forms (if (sequential? raw) raw [raw])]
        (mapv (fn [r]
                (gr/guard-rule
                 (cond-> r
                   (empty? (:rule/citations r))
                   (assoc :rule/citations (vec (remove nil? [id]))))))
              forms))
      (catch Exception e
        (log/warn e "guard: dropping a malformed guard-rule block"
                  {:entry-id id})
        []))
    []))

(m/=> parse-rules [:=> [:cat [:map {:closed false}]] [:vector [:map {:closed false}]]])

(defn- handle-query*
  "Invoke the memory query surface.

   Uses `opts`' `:query-fn` when one is injected (test double, or another host
   supplying its own memory surface); otherwise resolves the canonical memory
   CRUD handler at call time, which keeps this namespace a loadable leaf."
  [opts args]
  (if-let [f (:query-fn opts)]
    (f args)
    ((requiring-resolve 'hive-mcp.tools.memory.crud.query/handle-query) args)))

(defn- unwrap-entries
  "Parse a `handle-query` MCP response into a vector of entry maps.

   The canonical envelope is FLAT — {:type \"text\" :text \"<json>\" :isError ...}
   — which is the shape hive-knowledge.role.store/parse-query-entries also
   reads; the nested {:content [{:text …}]} form is accepted too so a
   transport that wraps does not break the source.

   Returns nil on an error envelope or missing text, which the caller reads as
   UNAVAILABLE (and throws) rather than as an empty rule set. Text that is not
   JSON (a truncated or oversized full-verbosity read) or JSON that is neither
   an array nor an object THROWS `{:error :guard/source-unavailable}` for the
   same reason: answering [] there disarmed every rule at once."
  [resp]
  (when-not (:isError resp)
    (when-let [text (or (:text resp)
                        (some-> resp :content first :text))]
      (let [parsed (try (json/read-str text :key-fn keyword)
                        (catch Exception e
                          (throw (ex-info "guard: memory rule source answered text that is not JSON (truncated or oversized?)"
                                          {:error :guard/source-unavailable
                                           :reason :unparseable-response
                                           :chars (count text)}
                                          e))))]
        (cond
          (sequential? parsed) (vec parsed)
          (map? parsed)        (vec (or (:results parsed) (:entries parsed) []))
          :else (throw (ex-info "guard: memory rule source answered JSON that holds no entries"
                                {:error :guard/source-unavailable
                                 :reason :unexpected-response-shape})))))))

(defn cap-reached?
  "True when a rule fetch answered `n` entries against a ceiling of `limit`:
   the backend may have held more, and every entry past the cap is a rule
   that never loads. Pure."
  [n limit]
  (boolean (and (pos-int? limit) (nat-int? n) (>= n limit))))

(m/=> cap-reached? [:=> [:cat :any :any] :boolean])

(defn- warn-if-capped!
  "Log a warning when `entries` filled the fetch ceiling `limit`. A full page
   is indistinguishable from a truncated one, and a truncated rule set
   disarms the rules past the cap with no other signal. Returns `entries`."
  [entries limit]
  (when (and entries (cap-reached? (count entries) limit))
    (log/warn "guard: the guard-rule fetch hit its ceiling; entries past it never load. Raise :limit on the memory source."
              {:fetched (count entries) :limit limit}))
  entries)

(defn- query-rule-entries
  "Fetch every memory entry tagged `guard-rule`, at full verbosity so the
   fenced block survives, across all scopes. Warns when the answer fills the
   ceiling, since rules past it would be dropped without a trace."
  [{:keys [directory limit] :as opts}]
  (let [limit (or limit default-limit)
        args  (cond-> {:tags [rule-tag]
                       :verbosity "full"
                       :scope "all"
                       :limit limit}
                directory (assoc :directory directory))]
    (warn-if-capped! (unwrap-entries (handle-query* opts args)) limit)))

(defonce ^:private warned-expiring
  ;; Entry ids already reported as expiring rules, so a guard that reloads its
  ;; rules every few seconds warns once per entry instead of flooding the log.
  (atom #{}))

(defn- warn-expiring-rules!
  "Log a warning, once per entry id, for every guard-rule entry that carries
   a non-blank :expires — a rule that will silently disarm itself. Returns
   the ids newly reported."
  [entries]
  (let [ids   (into [] (comp (filter expiring-rule-entry?) (keep :id)) entries)
        fresh (remove @warned-expiring ids)]
    (doseq [id fresh]
      (log/warn "guard: a guard-rule entry carries an expiry; the rule will stop firing when it expires. Re-set its duration to permanent."
                {:entry-id id
                 :expires  (:expires (some #(when (= id (:id %)) %) entries))}))
    (swap! warned-expiring into fresh)
    (vec fresh)))

(defrecord MemoryRuleSource [opts]
  gp/IGuardRuleSource

  (source-id [_] :source/memory-axioms)

  (load-rules [_]
    (let [entries (try
                    (query-rule-entries opts)
                    (catch Exception e
                      (throw (ex-info "guard: memory rule source is unavailable"
                                      {:error :guard/source-unavailable} e))))]
      (when (nil? entries)
        (throw (ex-info "guard: memory rule source returned an error envelope"
                        {:error :guard/source-unavailable})))
      (warn-expiring-rules! entries)
      (vec (mapcat parse-rules entries)))))

(defn make-memory-source
  "Construct a `MemoryRuleSource`.

   `opts` may carry:
     :directory — scope inference for the memory query.
     :limit     — fetch ceiling (default `default-limit`).
     :query-fn  — (fn [args] -> MCP response) replacing the memory CRUD
                  surface. The DIP seam: a test injects a stub here rather
                  than redefining a concretion, and a host without hive-mcp on
                  its classpath supplies its own memory surface.

   Construction does NOT read memory — rules load on `load-rules`, so a guard
   can be built before the memory backend is up."
  ([] (make-memory-source {}))
  ([opts] (->MemoryRuleSource (or opts {}))))

(m/=> make-memory-source [:function
                          [:=> [:cat] :any]
                          [:=> [:cat [:map {:closed false}]] :any]])
