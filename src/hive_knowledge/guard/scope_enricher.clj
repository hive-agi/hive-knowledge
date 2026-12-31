;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.scope-enricher
  "Guard-seam enricher that resolves the two event keys a SCOPED rule reads
   (hive-spi.guard.rule `:rule/projects` and `:rule/agent-kinds`):

     :project/ids  every HCR project the event touches plus every ancestor:
                   each `.hive-project.edn` at or above a touched directory,
                   and each manifest's declared `:parent`. The touched
                   directories are every directory the tool input names
                   (`dir-keys`), the directory of every path it names
                   (`file-keys`), and those of a shell command's path
                   operands (following its `cd`); with none named, the
                   command's directory (`hive-guard.core.match/event-cwd`).
                   The key stays absent, so a rule never fires on a guessed
                   project, when paths are named and none resolves, or when a
                   shell command may name paths it cannot read (`$`, a
                   backtick, `--opt=/abs`, a quoted absolute path). A
                   directory inside a linked worktree is also walked from its
                   main checkout, so a worktree outside the repo still sees
                   the repo's ancestors.

     :agent/kind   who acts, from identity a transport, a credential, a
                   harness or a registry stamped. An `agent_id` argument the
                   model wrote (`:agent/id-source :args`) is never read.
                     :ling          a ling marker (`agent-judge/ling-marked?`),
                                    an id the harness stamped (no
                                    `:agent/id-source`: the hook's
                                    CLAUDE_SWARM_SLAVE_ID), an id the ling-id
                                    port claims, or any other trusted id
                     :coordinator   a trusted id of the transport shape
                                    `coordinator:<token>` that the ling-id
                                    port denies is a ling; or a top-level
                                    session the coordinator-session port
                                    confirms, or one seen under such an id at
                                    the MCP seam
                     :human-session a top-level session a registered port denies
                     nil            nothing known: a rule scoped by agent kind
                                    does not fire (fail closed). This includes
                                    every `coordinator:<token>` id while no
                                    ling-id port is registered: the transport
                                    id is read from tool input a hive-agent
                                    ling can write, and a ling spawned under
                                    the name `coordinator` gets the same
                                    shape, so only a registry can tell.

   An event that already carries a key keeps it: a projection that knows
   better wins. Collect (the filesystem, the ports, the remembered sessions)
   is separated from Promote (`target-dirs`, `project-ids`, `agent-kind`,
   `observe`, `enrich-with`) so the strata test over injected lookups.

   The enricher runs on every guard event, in no fixed order relative to the
   other enrichers (`hive-knowledge.guard.addon/enrichers*` is a map); it
   reads only keys the projections set. Manifest and checkout lookups are
   cached for `cache-ttl-ms`, so a burst of events costs one walk."
  (:require [clojure.string :as str]
            [hive-dsl.context.identity :as ident]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.agent-judge :as aj]
            [hive-knowledge.guard.pred.project-scope :as ps]
            [malli.core :as m]))

;;; ---------------------------------------------------------------------------
;;; Value objects
;;; ---------------------------------------------------------------------------

(def dir-keys
  "Tool input keys whose value names a DIRECTORY the tool works in."
  #{:dir :directory :project-root :cwd :working_directory :root :worktree})

(def file-keys
  "Tool input keys whose value names a path the tool touches, file or
   directory: the rest of `project-scope/path-keys` plus the list-valued
   `:files` and `:paths`."
  (into (set (remove dir-keys ps/path-keys)) [:files :paths]))

(def Fx
  "The lookups the enricher reads, injected so Promote stays pure.

     :manifest-at          dir -> {:project-id :parent} or nil
     :checkout-of          dir -> the main checkout of a linked worktree, else dir
     :dir?                 path -> true when it names an existing directory
     :home                 the user's home, for `~` paths; nil leaves them
                           unresolved
     :ling-id?             agent id -> true (a registry knows it as a ling),
                           false (a registry knows it is not one) or nil
                           (unknown). A coordinator id counts only on false.
     :coordinator-session? session-id -> true, false or nil (unknown)"
  (m/schema [:map
             [:manifest-at ifn?]
             [:checkout-of ifn?]
             [:dir? ifn?]
             [:home [:maybe :string]]
             [:ling-id? ifn?]
             [:coordinator-session? ifn?]]))

(def Seen
  "Session keys seen acting as a coordinator at the MCP seam, each with the
   tick it was last seen at, and the next tick."
  (m/schema [:map [:tick :int] [:keys [:map-of :string :int]]]))

(def empty-seen
  "A `Seen` that remembers nothing."
  {:tick 0 :keys {}})

;;; ---------------------------------------------------------------------------
;;; Promote: pure over Fx
;;; ---------------------------------------------------------------------------

(defn- present [s]
  (when (and (string? s) (not (str/blank? s))) s))

(defn- resolve-path
  "`p` made absolute against `base`, or nil. A `~` path with no home stays
   unresolved rather than becoming a path under `/`."
  [p base home]
  (when-not (and (nil? home) (str/starts-with? p "~"))
    (ps/absolute p base home)))

(defn- dir-of [path dir?]
  (if (dir? path) path (some-> (java.io.File. ^String path) .getParent)))

(defn- opaque-command?
  "True when shell `cmd` may name paths `project-scope/shell-paths` cannot
   read: a variable or substitution (`$`, a backtick), an `--opt=/abs` value,
   or a quoted absolute path. Its touched projects are then unknown."
  [cmd]
  (boolean (some #(str/includes? cmd %) ["$" "`" "=/" "=~" "\"/" "'/" "\"~" "'~"])))

(defn target-dirs
  "The absolute directories `event` touches, distinct, or nil. See the
   namespace docstring."
  [event {:keys [home dir?]}]
  (let [home   (present home)
        in     (:tool/input event)
        cwd    (some-> (gm/event-cwd event) (resolve-path nil home))
        dirs   (ps/input-strings in dir-keys)
        files  (ps/input-strings in file-keys)
        cmd    (ps/command-of in)
        shell  (when (and cmd home) (ps/shell-paths cmd cwd home))
        found  (concat (keep #(resolve-path % cwd home) dirs)
                       (keep #(some-> (resolve-path % cwd home) (dir-of dir?)) files)
                       (keep #(dir-of % dir?) shell))]
    (cond
      (and cmd (or (nil? home) (opaque-command? cmd))) nil
      (seq found)                                      (vec (distinct found))
      (or (seq dirs) (seq files))                      nil
      cwd                                              [cwd]
      :else                                            nil)))

(m/=> target-dirs [:=> [:cat :map Fx] [:maybe [:sequential :string]]])

(defn project-ids
  "Ids of every manifest at or above each of `dirs` (and at or above its main
   checkout), plus each manifest's declared `:parent`. nil when none."
  [dirs {:keys [manifest-at checkout-of]}]
  (let [ds    (keep present dirs)
        roots (distinct (keep present (concat ds (map checkout-of ds))))
        ms    (mapcat #(map second (ps/manifests-above % manifest-at)) roots)]
    (not-empty (into #{}
                     (comp (mapcat (juxt :project-id :parent)) (keep present))
                     ms))))

(m/=> project-ids [:=> [:cat [:maybe [:sequential :string]] Fx] [:maybe [:set :string]]])

(def ^:private trusted-sources
  "Caller-id sources hive-guard.core.caller resolves without the model."
  #{:verified :transport})

(defn trusted-agent-id
  "`event`'s `:agent/id` when the transport, a verified credential or the
   harness stamped it, else nil. An id with no `:agent/id-source` comes from
   a projection that sets it only from harness data (the Claude Code hook's
   CLAUDE_SWARM_SLAVE_ID); `:args` is the model's own claim and is ignored."
  [event]
  (when-let [id (present (:agent/id event))]
    (let [src (:agent/id-source event)]
      (when (or (nil? src) (contains? trusted-sources src)) id))))

(m/=> trusted-agent-id [:=> [:cat :map] [:maybe :string]])

(def ^:private coordinator-prefix "coordinator:")

(defn coordinator-token
  "The session token of the transport coordinator id `id`:
   `coordinator:<token>` with a token hive-dsl's `session-id-shape?` accepts.
   Exact and case-sensitive, so a ling named `Coordinator-x` or `hivemind` is
   not one. nil otherwise. Pure."
  [id]
  (when (and (string? id) (str/starts-with? id coordinator-prefix))
    (let [tok (subs id (count coordinator-prefix))]
      (when (ident/session-id-shape? tok) tok))))

(m/=> coordinator-token [:=> [:cat :any] [:maybe :string]])

(defn- reserved-name?
  "True when `id` names a coordinator or the hivemind in any case: such an id
   without the transport shape is a claim, not an identity."
  [id]
  (let [l (str/lower-case id)]
    (or (str/starts-with? l "coordinator") (str/starts-with? l "hivemind"))))

(defn agent-kind
  "The kind of session `event` comes from, or nil. See the namespace docstring."
  [event {:keys [ling-id? coordinator-session?]}]
  (let [id (trusted-agent-id event)]
    (cond
      (aj/ling-marked? event)                 :ling
      (and id (nil? (:agent/id-source event))) :ling
      (and id (true? (ling-id? id)))          :ling
      (and id (coordinator-token id))         (when (false? (ling-id? id)) :coordinator)
      (and id (reserved-name? id))            nil
      id                                      :ling
      :else (when-let [sid (present (:session/id event))]
              (let [answer (coordinator-session? sid)]
                (cond (true? answer)  :coordinator
                      (false? answer) :human-session
                      :else           nil))))))

(m/=> agent-kind [:=> [:cat :map Fx] [:maybe :keyword]])

(defn enrich-with
  "`event` with `:project/ids` and `:agent/kind` resolved over `fx`, each added
   only when resolved and not already present."
  [event fx]
  (let [ids  (when-not (contains? event :project/ids)
               (project-ids (target-dirs event fx) fx))
        kind (when-not (contains? event :agent/kind)
               (agent-kind event fx))]
    (cond-> event
      ids  (assoc :project/ids ids)
      kind (assoc :agent/kind kind))))

(m/=> enrich-with [:=> [:cat :map Fx] :map])

;;; ---------------------------------------------------------------------------
;;; Coordinator sessions seen at the MCP seam (pure)
;;; ---------------------------------------------------------------------------

(def ^:private session-key-length
  "A coordinator's transport id is `coordinator:<first 8 chars of its harness
   session id>`, so 8 chars is the join key between the MCP seam and a hook.
   The same contract as hive-mcp's transport stamping; it is defined there."
  8)

(defn session-key
  "The join key of session id `sid`: its first `session-key-length` chars."
  [sid]
  (subs sid 0 (min session-key-length (count sid))))

(m/=> session-key [:=> [:cat :string] :string])

(defn coordinator-session-key
  "The session key `event`'s coordinator identity names, or nil. Only an
   `:agent/id` the transport or a credential stamped (`:agent/id-source`
   :transport or :verified) of the `coordinator-token` shape counts: never a
   model's claim, never a harness ling id. Pure."
  [event]
  (when (contains? trusted-sources (:agent/id-source event))
    (some-> (:agent/id event) coordinator-token session-key)))

(m/=> coordinator-session-key [:=> [:cat :map] [:maybe :string]])

(def max-seen
  "Ceiling on remembered coordinator session keys."
  4096)

(defn observe
  "`seen` with the session key of `event` marked as just seen, when `event`
   carries a coordinator identity (`coordinator-session-key`) that `ling-id?`
   positively denies is a ling (answers false). Past `cap` keys (default
   `max-seen`) the least recently seen half is forgotten. Pure."
  ([seen event ling-id?] (observe seen event ling-id? max-seen))
  ([{tick :tick known :keys :as seen} event ling-id? cap]
   (let [k (coordinator-session-key event)]
     (if (or (nil? k) (not (false? (ling-id? (:agent/id event)))))
       seen
       (let [ks (assoc known k tick)]
         {:tick (inc tick)
          :keys (if (> (count ks) cap)
                  (into {} (take (quot cap 2)) (sort-by (comp - val) ks))
                  ks)})))))

(m/=> observe [:function
               [:=> [:cat Seen :map ifn?] Seen]
               [:=> [:cat Seen :map ifn? pos-int?] Seen]])

(defn coordinator-session-answer
  "(fn [session-id] -> true | false | nil): `port`'s answer when it gives
   one, else true when `seen` holds the session's key. Never false on its
   own. Pure."
  [port seen]
  (fn [sid]
    (let [answer (port sid)]
      (if (some? answer)
        answer
        (when (contains? (:keys seen) (session-key sid)) true)))))

(m/=> coordinator-session-answer [:=> [:cat ifn? Seen] ifn?])

;;; ---------------------------------------------------------------------------
;;; Ports and boundary
;;; ---------------------------------------------------------------------------

(defonce ^:private coordinator-session-port*
  ;; session-id -> true | false | nil. nil = unknown, the default until a host
  ;; that knows which sessions are hive coordinators registers itself.
  (atom (constantly nil)))

(defonce ^:private ling-id-port*
  ;; agent-id -> true | false | nil. nil = unknown, the default until a host
  ;; with a swarm slave registry registers itself.
  (atom (constantly nil)))

(defonce ^:private seen*
  ;; The `Seen` of this process: a hook event (which carries only
  ;; `:session/id`) from a session seen at the MCP seam resolves to
  ;; :coordinator.
  (atom empty-seen))

(defn register-coordinator-session-port!
  "Install `f`, (fn [session-id] -> true | false | nil), as the answer to
   \"is this top-level session a hive coordinator?\". Returns f."
  [f]
  (reset! coordinator-session-port* f)
  f)

(m/=> register-coordinator-session-port! [:=> [:cat ifn?] ifn?])

(defn register-ling-id-port!
  "Install `f`, (fn [agent-id] -> true | false | nil), as the answer to \"is
   this id a registered ling?\" (a swarm slave registry). A ling a registry
   knows is a ling whatever name it was spawned under. Returns f."
  [f]
  (reset! ling-id-port* f)
  f)

(m/=> register-ling-id-port! [:=> [:cat ifn?] ifn?])

(defn- guarded
  "`f` answering nil instead of throwing."
  [f]
  (fn [x] (try (f x) (catch Exception _port-failed nil))))

(def cache-ttl-ms
  "How long a manifest or checkout lookup is reused."
  10000)

(def ^:private cache-cap
  "Ceiling on cached lookups per cache; past it the cache restarts."
  1024)

(defn- ttl-cached
  "`f` of one argument with its answers kept in `cache` (an atom) for
   `cache-ttl-ms`."
  [cache f]
  (fn [x]
    (let [now (System/currentTimeMillis)
          {:keys [at v]} (get @cache x)]
      (if (and at (< (- now at) cache-ttl-ms))
        v
        (let [v (f x)]
          (swap! cache (fn [c] (assoc (if (>= (count c) cache-cap) {} c) x {:at now :v v})))
          v)))))

(defonce ^:private manifest-cache* (atom {}))
(defonce ^:private checkout-cache* (atom {}))

(defn- existing-dir? [path]
  (try (.isDirectory (java.io.File. ^String path))
       (catch Exception _unreadable false)))

(defn fx-over
  "Fx over the real filesystem, manifest and checkout lookups cached. The
   ports are guarded so a throwing port answers nil (unknown), and `seen`
   backs the coordinator-session answer."
  [{:keys [coordinator-port ling-port seen]}]
  {:manifest-at          (ttl-cached manifest-cache* ps/read-manifest)
   :checkout-of          (ttl-cached checkout-cache* ps/main-checkout)
   :dir?                 existing-dir?
   :home                 (present (System/getProperty "user.home"))
   :ling-id?             (guarded ling-port)
   :coordinator-session? (coordinator-session-answer (guarded coordinator-port) seen)})

(m/=> fx-over [:=> [:cat [:map [:coordinator-port ifn?] [:ling-port ifn?] [:seen Seen]]] Fx])

(defn default-fx
  "`fx-over` the registered ports and this process's remembered sessions."
  []
  (fx-over {:coordinator-port @coordinator-session-port*
            :ling-port        @ling-id-port*
            :seen             @seen*}))

(m/=> default-fx [:=> [:cat] Fx])

(defn enrich
  "Guard-seam enricher: remember a coordinator identity (`observe`), then
   `enrich-with` over `default-fx`."
  [event]
  (let [ling? (guarded @ling-id-port*)]
    (swap! seen* observe event ling?))
  (enrich-with event (default-fx)))

(m/=> enrich [:=> [:cat :map] :map])
