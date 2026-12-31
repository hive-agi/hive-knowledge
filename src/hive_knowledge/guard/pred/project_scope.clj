;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.project-scope
  "`:pred/outside-session-projects`: a tool call that reaches a project the
   session was not opened for.

   The session's projects are derived from the event's `:cwd`:

     root     the TOPMOST directory at or above `:cwd` holding a
              `.hive-project.edn` manifest (the HCR father-root)
     allowed  the root's `:project-id` and declared `:parent`, every
              `:project-id` whose manifest lies under the root directory
              (to `scan-depth`), and the rule's `:match/allow-projects`

   A call matches when it names something outside that set:

     a path   a value under a key in `path-keys` (at any depth of the input),
              or an absolute, `~/`, `./`, `../`, `cd` or `git -C` operand of a
              shell command, whose nearest manifest is neither under the root
              directory nor carries an allowed id
     an id    a value under a key in `project-id-keys`, or a `scope` naming a
              project, that is not allowed. The `scope` of an agent broadcast
              (swarm `agent broadcast`, agent `broadcast`, either through
              multi) is a route when it is children, session or project, and
              names no project; its `project_id` is judged as any other
     all      a `scope` of \"all\" (every project at once), unless the rule
              sets `:match/allow-all-scope true`

   A path with no manifest above it is not a project and never matches.

   Total: no `:cwd`, no manifest above `:cwd`, an unreadable manifest and an
   unparseable command each match nothing rather than throwing."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-guard.core.match :as gm]
            [malli.core :as m]))

;;; ---------------------------------------------------------------------------
;;; Value objects
;;; ---------------------------------------------------------------------------

(def manifest-name ".hive-project.edn")

(def scan-depth
  "Directory levels below the root searched for child manifests."
  2)

(def path-keys
  "Input keys whose string value is a filesystem path."
  #{:file_path :path :directory :cwd :working_directory :file :notebook_path
    :dir :root :worktree :file-path :project-root})

(def project-id-keys
  "Input keys whose string value is a project id."
  #{:project_id :project-id :new_project_id :new-project-id})

(def scope-keys
  "Input keys whose value names a project, a path, or \"all\"."
  #{:scope :scopes})

(def classpath-mains
  "The `-m` mains whose `-cp` / `-classpath` / `--classpath` operand is a
   read-only classpath and must not be judged as a project path. `shell-paths`
   reads it, so widening the set needs no change there.

   `hive-agent.ss-monitor` is safe because it is a read-only monitor: it takes
   `--path` to a sixth-sense EDN, writes nothing and mutates no project, so the
   classpath it is handed can never be a project a session must be opened for
   (friction 0d3086e1). An addition must clear the same bar: a main that
   MUTATES a project named on its classpath does not belong here.

   The skip is keyed on the main name alone; the command's head is
   deliberately not pinned, so `some-launcher -cp X -m hive-agent.ss-monitor`
   skips X too. Harmless while the main name stays this narrow, and the narrow
   part is the main."
  #{"hive-agent.ss-monitor"})

(def ^:private skip-dirs
  #{"node_modules" "target" ".git" ".cpcache" ".shadow-cljs" "out" "build"})

;;; ---------------------------------------------------------------------------
;;; Pure: reading the call
;;; ---------------------------------------------------------------------------

(defn- key-in? [ks k]
  (contains? ks (if (keyword? k) k (keyword (str k)))))

(defn input-strings
  "Every non-blank string stored under a key in `ks`, at any depth of
   `input`. A sequential value contributes its string elements."
  [input ks]
  (into []
        (comp (filter map-entry?)
              (filter #(key-in? ks (key %)))
              (mapcat (fn [e] (let [v (val e)] (if (sequential? v) v [v]))))
              (filter string?)
              (remove str/blank?))
        (tree-seq coll? seq input)))

(m/=> input-strings [:=> [:cat :any [:set :keyword]] [:vector :string]])

(defn expand-home
  "`p` with a leading `~` replaced by `home`."
  [p home]
  (cond
    (= "~" p)                   home
    (str/starts-with? p "~/")   (str home (subs p 1))
    :else                       p))

(m/=> expand-home [:=> [:cat :string :string] :string])

(defn absolute
  "`p` (home-expanded) resolved against `base` and normalized, or nil when it
   is relative and there is no base."
  [p base home]
  (let [p (expand-home p home)]
    (try
      (cond
        (.isAbsolute (io/file p)) (str (.normalize (.toPath (io/file p))))
        (str/blank? base)         nil
        :else                     (str (.normalize (.toPath (io/file base p)))))
      (catch Exception _bad-path nil))))

(m/=> absolute [:=> [:cat :string [:maybe :string] :string] [:maybe :string]])

(defn- path-token? [tok]
  (or (str/starts-with? tok "/") (str/starts-with? tok "~/") (= "~" tok)
      (str/starts-with? tok "./") (str/starts-with? tok "../")))

(defn- head-basename [toks]
  (let [h (or (first toks) "")]
    (if (str/includes? h "/") (last (str/split h #"/")) h)))

(defn- git-dash-C [toks]
  (second (drop-while #(not= "-C" %) toks)))

(def ^:private classpath-flags
  "The flags that name a classpath, each owning the token after it. Only
   `-cp`, `-classpath` and `--classpath` are handled: they are the spellings
   `bb` and `java` accept for a classpath. A glued `-cp=X` is not read, but it
   is never collected as a path either (no path-token prefix), so reading it
   would be a no-op."
  #{"-cp" "-classpath" "--classpath"})

(def ^:private value-flags
  "Every flag that owns the token after it as its operand. A segment is read
   left to right so a `-m` sitting in VALUE position (e.g. the `-m` in
   `-e -m main`) is not mistaken for the `-m` flag."
  (into #{"-m" "-e" "-x"} classpath-flags))

(defn classpath-operand-indices
  "Indices in the segment `toks` of the operand of each `-cp` / `-classpath` /
   `--classpath`, when the segment's LAST `-m <main>` names a main in
   `classpath-mains`; else #{}. Tokens are read left to right, each flag
   consuming the operand it owns, so a `-m` in value position exempts nothing
   and a second `-m` (the one that actually runs) overrides the first. Pure."
  [toks]
  (let [v (vec toks)
        n (count v)]
    (loop [i 0 cp #{} main nil]
      (if (>= i n)
        (if (contains? classpath-mains main) cp #{})
        (let [t       (nth v i)
              operand (when (< (inc i) n) (nth v (inc i)))]
          (if (contains? value-flags t)
            (recur (+ i 2)
                   (if (and (contains? classpath-flags t) operand) (conj cp (inc i)) cp)
                   (if (and (= "-m" t) operand) operand main))
            (recur (inc i) cp main)))))))

(m/=> classpath-operand-indices [:=> [:cat [:sequential :string]] [:set :int]])

(defn shell-paths*
  "Absolute paths a shell `command` names, following `cd` from `cwd`: the
   path-looking operands of every segment, the operand of `cd` and the `-C`
   operand of `git`. UNFILTERED: unlike `shell-paths` it keeps a listed
   main's classpath operand. `violations` uses it for the admission leg, so
   the ids admitted by `worktree-child-ids` never depend on a path being
   judged. Each path once, in order of appearance. Pure."
  [command cwd home]
  (->> (try (gm/tokenize (or command "")) (catch Exception _unparseable []))
       (reduce (fn [{:keys [dir] :as acc} toks]
                 (let [acc (update acc :paths into
                                   (keep #(absolute % dir home)
                                         (filter path-token? toks)))]
                   (case (head-basename toks)
                     "cd"  (let [d (absolute (or (second toks) "~") dir home)]
                             (cond-> (assoc acc :dir d) d (update :paths conj d)))
                     "git" (if-let [d (some-> (git-dash-C toks) (absolute dir home))]
                             (update acc :paths conj d)
                             acc)
                     acc)))
               {:dir cwd :paths []})
       :paths
       distinct
       vec))

(m/=> shell-paths* [:=> [:cat [:maybe :string] [:maybe :string] :string] [:vector :string]])

(defn shell-paths
  "`shell-paths*` with the read-only classpath of a listed main removed, for
   JUDGING only: the `-cp` / `-classpath` / `--classpath` operand of a segment
   whose `-m` main is in `classpath-mains` is a classpath, not a project path,
   and is not collected. `violations` judges with this but admits with
   `shell-paths*`, so a path that stops being judged never stops being
   admitted. Pure."
  [command cwd home]
  (->> (try (gm/tokenize (or command "")) (catch Exception _unparseable []))
       (reduce (fn [{:keys [dir] :as acc} toks]
                 (let [skip    (classpath-operand-indices toks)
                       operand (keep-indexed (fn [i t] (when-not (skip i) t)) toks)
                       acc     (update acc :paths into
                                       (keep #(absolute % dir home) (filter path-token? operand)))]
                   (case (head-basename toks)
                     "cd"  (let [d (absolute (or (second toks) "~") dir home)]
                             (cond-> (assoc acc :dir d) d (update :paths conj d)))
                     "git" (if-let [d (some-> (git-dash-C toks) (absolute dir home))]
                             (update acc :paths conj d)
                             acc)
                     acc)))
               {:dir cwd :paths []})
       :paths
       distinct
       vec))

(m/=> shell-paths [:=> [:cat [:maybe :string] [:maybe :string] :string] [:vector :string]])

(defn- project-before-at
  "`id` without a trailing `@...` suffix, or nil when nothing precedes the
   `@`. A carto worktree scope id is `<project-id>@<branch>` (`/` in the
   branch spelled `~`), and it names the project before the `@`. Pure."
  [id]
  (if-let [i (str/index-of id "@")]
    (not-empty (subs id 0 i))
    id))

(defn scope-target
  "What one `scope` value names: :all, a project id, or nil (global, auto,
   a path, or another facet). A carto worktree scope id
   (`hive-assay@feat~advert-lab`) names the project before its `@`."
  [s]
  (let [t (str/trim s)]
    (cond
      (= "all" (str/lower-case t))          :all
      (str/starts-with? t "scope:project:") (project-before-at (subs t (count "scope:project:")))
      (str/includes? t ":")                 nil
      (str/includes? t "/")                 nil
      (#{"global" "auto" "nil"} t)          nil
      :else                                 (project-before-at t))))

(m/=> scope-target [:=> [:cat :string] [:or [:= :all] :string :nil]])

(defn command-of
  "The shell command a tool input `in` carries (`command` or `cmd`), or nil.
   Pure."
  [in]
  (when (map? in)
    (some #(let [v (get in %)] (when (string? v) v)) [:command "command" :cmd "cmd"])))

;;; --- broadcast routes ---------------------

(def broadcast-route-scopes
  "The `scope` values of an agent broadcast that name a ROUTE, not a project:
   who hears the prompt (the caller's lings, its session's lings, the lings
   of `project_id`). Matched exactly, as the broadcast handler matches them.
   \"all\" is not here: it reaches the lings of every project, so it stays
   judged as `scope \\\"all\\\"`."
  #{"children" "session" "project"})

(def broadcast-commands
  "Normalized tool name -> the command words that are an agent broadcast:
   the swarm tool's `agent broadcast` (and its bare `broadcast` alias) and the
   agent tool's own `broadcast`."
  {"swarm" #{["broadcast"] ["agent" "broadcast"]}
   "agent" #{["broadcast"]}})

(defn- field
  "`k` of map `m`, keyword or string spelling."
  [m k]
  (when (map? m) (let [v (get m k)] (if (some? v) v (get m (name k))))))

(defn broadcast-call?
  "True when `tool` (any vendor spelling) called with `command` is an agent
   broadcast (see `broadcast-commands`). Pure."
  [tool command]
  (let [t (gm/normalize-tool-name (some-> tool str))]
    (boolean (and t (string? command)
                  (contains? (get broadcast-commands t #{})
                             (str/split (str/trim command) #"\s+"))))))

(m/=> broadcast-call? [:=> [:cat :any :any] :boolean])

(defn- drop-route-scope
  "`m` without its own `scope` when that names a broadcast route."
  [m]
  (reduce (fn [m k] (if (contains? broadcast-route-scopes (get m k)) (dissoc m k) m))
          m [:scope "scope"]))

(defn without-broadcast-routes
  "Tool input `in` of a call to `tool`, with the route `scope` of each agent
   broadcast it carries removed, and nothing else changed. A broadcast is the
   call itself (swarm `agent broadcast`, agent `broadcast`) or, through the
   multi tool, a single dispatch `{tool command}` (no `dsl`, no `operations`)
   or one batch operation, whose blank tool and command are inherited from
   the top level as multi's `batch-route` does. Only the broadcast map's own
   `scope` key is touched; a scope nested deeper is read as before. Pure."
  [tool in]
  (cond
    (not (map? in))
    in

    (broadcast-call? tool (command-of in))
    (drop-route-scope in)

    (= "multi" (gm/normalize-tool-name (some-> tool str)))
    (let [top-tool (field in :tool)
          top-cmd  (field in :command)
          ops      (field in :operations)
          ops-key  (if (contains? in :operations) :operations "operations")]
      (cond
        (some? (field in :dsl))
        in

        (sequential? ops)
        (assoc in ops-key
               (mapv (fn [op]
                       (if (and (map? op)
                                (broadcast-call?
                                 (let [t (field op :tool)] (if (str/blank? (str t)) top-tool t))
                                 (let [c (field op :command)] (if (str/blank? (str c)) top-cmd c))))
                         (drop-route-scope op)
                         op))
                     ops))

        (and (nil? ops) (broadcast-call? top-tool top-cmd))
        (drop-route-scope in)

        :else
        in))

    :else
    in))

(m/=> without-broadcast-routes [:=> [:cat :any :any] :any])

(m/=> command-of [:=> [:cat :any] [:maybe :string]])

;;; ---------------------------------------------------------------------------
;;; Pure: judging the call, over injected filesystem lookups
;;; ---------------------------------------------------------------------------

(defn- parent-dir [d]
  (some-> d io/file .getParentFile .getPath))

(defn manifests-above
  "[[dir manifest] ...] for each directory at or above `path` whose manifest
   `manifest-at` returns, nearest first."
  [path manifest-at]
  (loop [d path acc []]
    (if (str/blank? d)
      acc
      (recur (parent-dir d) (if-let [m (manifest-at d)] (conj acc [d m]) acc)))))

(m/=> manifests-above [:=> [:cat [:maybe :string] ifn?] [:vector [:tuple :string :map]]])

(defn session-root
  "[dir manifest] of the topmost manifest at or above `cwd`, or nil."
  [cwd manifest-at]
  (peek (manifests-above cwd manifest-at)))

(m/=> session-root [:=> [:cat [:maybe :string] ifn?] [:maybe [:tuple :string :map]]])

(defn under?
  "True when `dir` is `root` or lies below it."
  [dir root]
  (or (= dir root) (str/starts-with? dir (str root "/"))))

(m/=> under? [:=> [:cat :string :string] :boolean])

(defn path-outside?
  "True when the nearest manifest above `path` is outside `root-dir`, carries
   an id not in `allowed`, and does not lie in a linked worktree whose main
   checkout (`:checkout-of`, default identity) is under `root-dir`. The last
   clause admits a NEW child repo whose manifest exists only on a feature
   branch checked out in a worktree elsewhere."
  [path {:keys [root-dir allowed checkout-of] :or {checkout-of identity}} manifest-at]
  (let [[near-dir near-m] (first (manifests-above path manifest-at))]
    (boolean (and near-m
                  (not (under? near-dir root-dir))
                  (not (contains? allowed (:project-id near-m)))
                  (not (under? (or (checkout-of near-dir) near-dir) root-dir))))))

(m/=> path-outside? [:=> [:cat :string [:map [:root-dir :string] [:allowed [:set :string]]] ifn?] :boolean])

(defn worktree-child-ids
  "Project ids of the nearest manifests above `dirs` that sit in a linked
   worktree whose main checkout (its git-common-dir) lies under `root-dir`.
   Such a worktree is a child even when the main checkout carries no
   manifest yet (a new repo whose manifest exists only on its feature
   branch), so its project id is admitted alongside its paths (see
   `path-outside?`). `checkout-of` maps a dir to its main checkout, else the
   dir. Pure."
  [dirs root-dir manifest-at checkout-of]
  (into #{}
        (keep (fn [d]
                (let [[near-dir near-m] (first (manifests-above d manifest-at))
                      main             (some-> near-dir checkout-of)]
                  (when (and near-m main
                             (not= main near-dir)
                             (under? main root-dir))
                    (:project-id near-m)))))
        dirs))

(m/=> worktree-child-ids [:=> [:cat [:sequential :string] :string ifn? ifn?] [:set :string]])

(defn violations
  "What `event` names outside its session's projects, as
   [{:kind :path|:project|:all :value v}]. Empty when the session has no
   root. `fx` supplies :manifest-at (dir -> manifest or nil), :descendant-ids
   (root dir -> id set), :home, and optionally :checkout-of (dir -> the main
   checkout a linked worktree belongs to, else the dir itself), which is
   applied to `:cwd` before its root is looked up, and to a path's nearest
   manifest dir (see `path-outside?`). The project id of a manifest in a
   linked worktree whose main checkout lies under the root (`:cwd` or a
   named path) is allowed too: see `worktree-child-ids`."
  [event match-spec {:keys [manifest-at descendant-ids home checkout-of]
                     :or   {checkout-of identity}}]
  (let [cwd  (some-> (:cwd event) (absolute nil home))
        home-dir (some-> cwd checkout-of)]
    (if-let [[root-dir root-m] (some-> home-dir (session-root manifest-at))]
      (let [in      (or (:tool/input event) {})
            cmd     (command-of in)
            fields  (keep #(absolute % cwd home) (input-strings in path-keys))
            paths   (concat fields (shell-paths cmd cwd home))   ; judged
            admit   (concat fields (shell-paths* cmd cwd home))  ; admits ids
            allowed (-> (set (remove nil? [(:project-id root-m) (:parent root-m)]))
                        (into (descendant-ids root-dir))
                        (into (:match/allow-projects match-spec))
                        (into (worktree-child-ids (cons cwd admit) root-dir
                                                  manifest-at checkout-of)))
            ctx     {:root-dir root-dir :allowed allowed :checkout-of checkout-of}
            scopes  (keep scope-target
                          (input-strings (without-broadcast-routes (:tool/name event) in)
                                         scope-keys))
            ids     (concat (input-strings in project-id-keys) (remove #{:all} scopes))]
        (-> []
            (into (comp (distinct)
                        (filter #(path-outside? % ctx manifest-at))
                        (map (fn [p] {:kind :path :value p})))
                  paths)
            (into (comp (distinct)
                        (remove allowed)
                        (map (fn [id] {:kind :project :value id})))
                  ids)
            (cond-> (and (some #{:all} scopes) (not (:match/allow-all-scope match-spec)))
              (conj {:kind :all :value "all"}))))
      [])))

(m/=> violations [:=> [:cat :map :map [:map [:manifest-at ifn?] [:descendant-ids ifn?] [:home [:maybe :string]] [:checkout-of {:optional true} ifn?]]] [:vector [:map [:kind [:enum :path :project :all]] [:value :any]]]])

(defn violation-projects
  "The project ids `event` reaches outside its session, as a non-empty set,
   or nil when it reaches none or reaches `scope \"all\"` (every project at
   once is not a project a grant can name). A path violation counts as the
   id of its nearest manifest. `fx` as for `violations`. Pure."
  [event match-spec {:keys [manifest-at] :as fx}]
  (let [vs (violations event match-spec fx)]
    (when (and (seq vs) (not-any? #(= :all (:kind %)) vs))
      (let [ids (into #{}
                      (map (fn [{:keys [kind value]}]
                             (if (= :path kind)
                               (-> (manifests-above value manifest-at) first second :project-id)
                               value)))
                      vs)]
        (when (and (seq ids) (not-any? nil? ids)) ids)))))

(m/=> violation-projects [:=> [:cat :map :map [:map [:manifest-at ifn?]]] [:maybe [:set :string]]])

;;; ---------------------------------------------------------------------------
;;; Boundary: the filesystem
;;; ---------------------------------------------------------------------------

(defn read-manifest
  "{:project-id :parent} from the manifest in `dir`, or nil when there is none
   or it cannot be read."
  [dir]
  (try
    (let [f (io/file dir manifest-name)]
      (when (.isFile f)
        (let [m (edn/read-string (slurp f))]
          (when (and (map? m) (string? (:project-id m)))
            (select-keys m [:project-id :parent])))))
    (catch Exception _unreadable nil)))

(m/=> read-manifest [:=> [:cat :string] [:maybe [:map [:project-id :string] [:parent {:optional true} :string]]]])

(defn main-checkout
  "The main checkout `dir` belongs to when its nearest `.git` is a FILE
   pointing at `<main>/.git/worktrees/<name>` (a linked worktree), else `dir`
   itself. A relative `gitdir:` is resolved against the directory holding
   that `.git` file. Unreadable or unrecognised: `dir`."
  [dir]
  (try
    (loop [f (io/file dir)]
      (if (nil? f)
        dir
        (let [g (io/file f ".git")]
          (cond
            (.isDirectory g) dir
            (.isFile g)      (let [line (str/trim (slurp g))
                                   i    (str/index-of line "/.git/worktrees/")]
                               (if (and (str/starts-with? line "gitdir:") i)
                                 (let [p (str/trim (subs line (count "gitdir:") i))]
                                   (if (.isAbsolute (io/file p))
                                     p
                                     (str (.normalize (.toPath (io/file f p))))))
                                 dir))
            :else            (recur (.getParentFile f))))))
    (catch Exception _unreadable dir)))

(m/=> main-checkout [:=> [:cat :string] :string])

(defn scan-ids
  "Project ids of the manifests under `root-dir`, `depth` levels deep."
  [root-dir depth]
  (letfn [(walk [^java.io.File f d]
            (let [here (some-> (read-manifest (.getPath f)) :project-id vector)]
              (if (zero? d)
                here
                (into (vec here)
                      (mapcat #(walk % (dec d)))
                      (->> (or (.listFiles f) [])
                           (filter #(.isDirectory ^java.io.File %))
                           (remove #(or (str/starts-with? (.getName ^java.io.File %) ".")
                                        (skip-dirs (.getName ^java.io.File %)))))))))]
    (try (set (walk (io/file root-dir) depth))
         (catch Exception _unreadable #{}))))

(m/=> scan-ids [:=> [:cat :string :int] [:set :string]])

(def ^:private ttl-ms 300000)

(defonce ^:private scan-cache (atom {}))

(defn cached-descendant-ids
  "`scan-ids` of `root-dir`, cached for five minutes."
  [root-dir]
  (let [now (System/currentTimeMillis)
        {:keys [at ids]} (get @scan-cache root-dir)]
    (if (and at (< (- now at) ttl-ms))
      ids
      (let [ids (scan-ids root-dir scan-depth)]
        (swap! scan-cache assoc root-dir {:at now :ids ids})
        ids))))

(m/=> cached-descendant-ids [:=> [:cat :string] [:set :string]])

(defn filesystem-fx
  "The lookups `violations` needs, against the real filesystem."
  []
  {:manifest-at    read-manifest
   :descendant-ids cached-descendant-ids
   :checkout-of    main-checkout
   :home           (System/getProperty "user.home")})

(m/=> filesystem-fx [:=> [:cat] [:map [:manifest-at ifn?] [:descendant-ids ifn?] [:checkout-of ifn?] [:home [:maybe :string]]]])

(defn pred-outside-session-projects
  "`:pred/outside-session-projects`: see the namespace docstring."
  [event match-spec]
  (boolean
   (seq (try (violations event match-spec (filesystem-fx))
             (catch Exception _could-not-judge nil)))))

(m/=> pred-outside-session-projects [:=> [:cat :map :map] :boolean])

(defn register-preds!
  "Install `:pred/outside-session-projects` in the guard registry. Idempotent."
  []
  (gm/register-pred! :pred/outside-session-projects #'pred-outside-session-projects))

(m/=> register-preds! [:=> [:cat] :any])
