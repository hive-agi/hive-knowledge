;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.working-memory.addon
  "Addon glue of the working-memory verbs: what the hive sees of them.

     memory command=\"workspace put|get|delta|settle|abandon|activate|help\"

   Mounted as the `workspace` subdomain of the `memory` composite tool, the way
   hive-knowledge.artifacts.addon mounts `artifact`: one contribution whose
   handler is a command tree. Installed by the `:working-memory` post-init
   hook.

   THE STORE. The working-memory store is opened from the host config key
   `[:services :working-memory]`, e.g.
     {:backend :datalevin :path \"/home/<u>/.local/share/hive-mcp/working-memory/datalevin\"}
   through `hive-working-memory.config/open-store`, resolved SOFTLY with
   requiring-resolve (that module is built by a sibling card and may be
   absent). A store already installed in hive-spi.working-memory.registry is
   used as is. With no store, install! installs nothing into the registry,
   registers no block, answers {:status :no-store}, and every verb but `help`
   answers {:status :no-store}.

   Every host touch is soft (hive-addon.host); with no host nothing fails."
  (:require [clojure.string :as str]
            [hive-addon.host :as host]
            [hive-addon.registry.commands :as addon-cmds]
            [hive-knowledge.host.ext :as ext]
            [hive-knowledge.host.kg :as kg]
            [hive-knowledge.working-memory.activation :as activation]
            [hive-knowledge.working-memory.block :as block]
            [hive-knowledge.working-memory.consolidation :as consolidation]
            [hive-knowledge.working-memory.holder :as holder]
            [hive-knowledge.working-memory.verbs :as verbs]
            [hive-spi.memory.ports :as mem]
            [hive-spi.memory.registry :as mem-registry]
            [hive-spi.working-memory.registry :as wm-registry]
            [malli.core :as m]
            [taoensso.timbre :as log]))

(def contributor
  "The addon key the subdomain is contributed under (retracted with the addon)."
  :hive-knowledge)

(def config-path
  "Where the host config names the working-memory store."
  [:services :working-memory])

(host/defsoft add-edge!
  'hive-mcp.knowledge-graph.edges/add-edge!
  :absent (constantly nil))

(host/defsoft get-in-config
  'hive-mcp.config.core/get-in-config
  :absent (constantly nil))

(host/defsoft current-caller-id
  'hive-mcp.context.request/current-caller-id
  :absent (constantly nil))

(host/defsoft query-directory
  'hive-mcp.tools.memory.crud.query/query-directory
  :absent (constantly nil))

(host/defsoft current-project-id
  'hive-mcp.tools.memory.scope/get-current-project-id
  :absent (constantly nil))

(host/defsoft auto-scope-filter
  'hive-mcp.tools.memory.crud.query/apply-auto-scope-filter
  :absent (fn [entries & _] entries))

(host/defsoft visible-project-ids
  'hive-mcp.project.tree/visible-project-ids
  :absent (fn [ids] (vec ids)))

;; =============================================================================
;; Live ports
;; =============================================================================

(defn- kanban-task [id]
  (try (when-let [reg? (requiring-resolve 'hive-spi.kanban.registry/registered?)]
         (when (reg? :IKanbanRead)
           ((requiring-resolve 'hive-spi.kanban.registry/get-task) id)))
       (catch Throwable _ nil)))

(defn- memory-entry [id]
  (try (when (mem-registry/store-set?)
         (mem/get-entry (mem-registry/get-store) id))
       (catch Throwable _ nil)))

(defn- plan-title [content]
  (some-> (str content) str/split-lines first (str/replace #"^#+\s*" "") str/trim not-empty))

(defn kanban-card?
  "True when X (a kanban port Task or a memory entry) is a kanban card: its
   tags carry \"kanban\" or its task type says so. The live kanban provider
   (hive-mcp CoreKanban.get-task) wraps ANY memory entry as a Task, so its
   answer alone does not make an id a card."
  [x]
  (boolean
   (and (map? x)
        (or (some #{"kanban"} (map str (:tags x)))
            (= "kanban" (some-> (or (:task-type x) (get-in x [:content :task-type])) name))))))

(defn- memory-workspace
  "The workspace a memory ENTRY names: a card when it is a kanban card, a
   plan when its type is plan, else nil."
  [e]
  (when (map? e)
    (cond
      (kanban-card? e)
      (let [c (:content e)]
        {:kind :card
         :title (if (map? c) (:title c) (plan-title c))
         :description (if (map? c) (:description c) (str c))
         :tags (vec (:tags e))})

      (= "plan" (some-> (:type e) name))
      {:kind :plan :title (plan-title (:content e))
       :description (str (:content e)) :tags (vec (:tags e))})))

(defn resolve-workspace*
  "{:kind :card|:plan :title :description :tags} for WS through PORTS
   {:kanban-task (fn [id]) :memory-entry (fn [id])}, or nil when WS names
   neither a kanban card nor a plan memory. The kanban answer counts only
   when it is a kanban card; anything else falls through to the memory
   entry, where a plan is a plan and the rest is nil."
  [{:keys [kanban-task memory-entry]} ws]
  (let [t (when kanban-task (kanban-task ws))]
    (if (kanban-card? t)
      {:kind :card :title (:title t) :description (:description t) :tags (vec (:tags t))}
      (memory-workspace (when memory-entry (memory-entry ws))))))

(defn resolve-workspace
  "resolve-workspace* over the live kanban read port and memory store, with
   the workspace's :id."
  [ws]
  (some-> (resolve-workspace* {:kanban-task kanban-task :memory-entry memory-entry} ws)
          (assoc :id ws)))

(defn workspace-project
  "The project id a resolved workspace INFO belongs to: its first
   scope:project:<id> tag, else its :project-id, else nil."
  [info]
  (or (some-> (consolidation/scope-tag (:tags info)) (subs (count "scope:project:")))
      (:project-id info)))

(defn caller-project
  "The project the memory tool's own reads resolve for PARAMS: the explicit
   :directory, else the request directory, else the caller-directory chain
   (hive-mcp.tools.memory.crud.query/query-directory), as a project id."
  [params]
  (current-project-id (query-directory (:directory params))))

(defn workspace-visible?
  "True when the workspace INFO is visible to the caller of PARAMS. Two
   grounds, either is enough:
     - the rule `memory query` applies to its reads (scope auto, descendants
       included: hive-mcp.tools.memory.crud.query/apply-auto-scope-filter over
       the caller's project);
     - INFO is a card the caller works (holder/works-card?), whatever project
       it runs in. The caller is the request's own identity, never a param a
       model can write.
   Neither holds for a project hidden from the session by a :project/visible
   record hook (an enclave; hive-mcp.project.tree). With no host the scope
   rule and the enclave check both pass."
  [params info]
  (let [entry {:tags (vec (:tags info)) :project-id (:project-id info)}
        proj  (workspace-project info)]
    (boolean
     (and (or (nil? proj) (seq (visible-project-ids [proj])))
          (or (seq (auto-scope-filter [entry] (or (caller-project params) "global") true))
              (and (= :card (:kind info))
                   (holder/works-card? (holder/live-ports) (current-caller-id) (:id info))))))))

(defn block-visible?
  "The block's scope gate: WS resolves and is visible to the caller of the
   request in flight (the emitter runs inside it, so the request directory
   names the caller's project)."
  [ws]
  (boolean (when-let [info (resolve-workspace ws)]
             (workspace-visible? {} info))))

(defn link-edge!
  "Add FROM --RELATION--> TO in the host KG unless that edge already exists
   (so a restart, which loses the consolidator's cache, never mints a second
   one); the edge id, or nil when the host has no KG."
  [from to relation]
  (if-let [e (kg/find-edge from to relation)]
    (or (:kg-edge/id e) "existing")
    (let [r (add-edge! {:from from :to to :relation relation
                        :source-type :automated :created-by "hive-knowledge.working-memory"})]
      (when (string? r) r))))

(defn- edge-row [e]
  {:from (:kg-edge/from e) :to (:kg-edge/to e) :relation (:kg-edge/relation e)})

(defn edges-of
  "Every KG edge touching ID, both directions, as {:from :to :relation}."
  [id]
  (let [rows (concat (kg/get-edges-from id) (kg/get-edges-to id))]
    (vec (keep #(when (map? %) (edge-row %)) rows))))

(defn consolidation-deps
  "The live deps of the consolidator."
  []
  {:memory-store      #(when (mem-registry/store-set?) (mem-registry/get-store))
   :link!             link-edge!
   :resolve-workspace resolve-workspace
   :now-iso           #(str (java.time.Instant/now))})

(defn activation-deps
  "The live deps of the activator."
  []
  {:store             wm-registry/get-store
   :resolve-workspace resolve-workspace
   :edges             edges-of
   :subscribe!        block/subscribe!
   :write-count       block/write-count})

(defn caller-of
  "The caller of a call. In order: the transport's `_caller_id` (the MCP
   lane, bb-mcp), else the request context's caller id (soft-resolved
   hive-mcp.context.request/current-caller-id: the verified id, or the
   server loop's ling id inside executor/execute-tool-calls), else
   `agent_id` (the headless lane: hive-agent tools/bridge dispatch-tool-call
   calls executor/execute-tool with :agent_id set to the ling id and no
   _caller_id and no request ctx), else \"coordinator\"."
  [params]
  (let [present (fn [s] (let [t (str/trim (str s))] (when-not (str/blank? t) t)))]
    {:agent (or (present (:_caller_id params))
                (present (try (current-caller-id) (catch Throwable _ nil)))
                (present (:agent_id params))
                "coordinator")}))

(defn live-ctx
  "The CTX the verbs run with for PARAMS."
  [params]
  {:store             (when (wm-registry/store-set?) (wm-registry/get-store))
   :consolidator      (wm-registry/get-consolidator)
   :activator         (wm-registry/get-activator)
   :resolve-workspace resolve-workspace
   :visible?          #(workspace-visible? params %)
   :caller            (caller-of params)
   :cursor-of         block/reader-cursor
   :set-cursor!       block/set-cursor!
   :note-write!       block/note-write!
   :release!          block/unsubscribe!})

;; =============================================================================
;; Command tree
;; =============================================================================

(defn- reply [v] {:type "text" :text (pr-str v)})

(defn- run-verb
  [verb-fn ctx-fn params]
  (let [ctx (ctx-fn params)]
    (reply (if (:store ctx)
             (verb-fn ctx params)
             {:status :no-store
              :fix (str "no working-memory store is installed: the operator sets "
                        (pr-str config-path) " in ~/.config/hive-mcp/config.edn and reloads hive.knowledge")}))))

(defn handlers
  "The command tree of the `workspace` subdomain, over CTX-FN (params -> ctx)."
  ([] (handlers live-ctx))
  ([ctx-fn]
   {:put      (fn [p] (run-verb verbs/put ctx-fn p))
    :get      (fn [p] (run-verb verbs/get-entry ctx-fn p))
    :delta    (fn [p] (run-verb verbs/delta ctx-fn p))
    :settle   (fn [p] (run-verb verbs/settle ctx-fn p))
    :abandon  (fn [p] (run-verb verbs/abandon ctx-fn p))
    :activate (fn [p] (run-verb verbs/activate ctx-fn p))
    :help     (fn [p] (reply (verbs/help nil p)))}))

(def params
  "The call params the subdomain adds to the memory tool's schema."
  {"workspace"         {:type "string" :description "[workspace *] REQUIRED. Kanban card id or plan memory id (yyyyMMddHHmmss-xxxxxxxx)"}
   "key"               {:type "string" :description "[workspace put/get/settle/abandon] Entry key, the CAS unit (<= 128 chars)"}
   "claim"             {:type "string" :description "[workspace put/settle] What the entry asserts (<= 16384 chars)"}
   "expected_revision" {:type "integer" :description "[workspace put/settle/abandon] The revision you read; omit on put to create"}
   "sha"               {:type "string" :description "[workspace put] Commit the claim speaks about"}
   "branch"            {:type "string" :description "[workspace put] Branch of that commit"}
   "supersedes"        {:type "string" :description "[workspace put] Entry id of a settled/abandoned entry this one replaces"}
   "run"               {:type "string" :description "[workspace put/settle/abandon] Chat-point run id (provenance; the first one recorded is kept)"}
   "owner"             {:type "string" :description "[workspace put] Reassign the entry to this agent; without it an update keeps the stored owner"}
   "cursor"            {:type "object" :description "[workspace delta] {key: revision} you hold; omit to use your server cursor"}
   "max_entries"       {:type "integer" :description "[workspace delta] Entry cap"}
   "max_chars"         {:type "integer" :description "[workspace get/delta/activate] Size cap in chars (delta 8000, activate 6000)"}
   "reason"            {:type "string" :description "[workspace abandon] REQUIRED. Why; becomes the claim"}
   "hops"              {:type "integer" :description "[workspace activate] KG hops 1 or 2 (default 1)"}})

(def contribution
  "What `install!` contributes to the memory tool."
  {"workspace"
   {:handler     (handlers)
    :params      params
    :description (str "Short-term memory of one kanban card or plan: claims with a status (put, get, delta), "
                      "settle/abandon fold them into ONE long-term memory linked to the card, activate returns the card brief, "
                      "settled and live claims and subscribes you to the ---WORKSPACE--- block. `workspace help` lists params. "
                      "Example: memory command=\"workspace put\" workspace=<card id> key=plan claim=\"step 2 green\"")}})

;; =============================================================================
;; Install
;; =============================================================================

(defonce ^{:doc "Canonical store path -> the ONE store opened on it in this JVM.
                 Two open-store calls on one directory would give two lock sets
                 and two watcher maps (review 20261206153105-76a33f3e, S2), so
                 every opener goes through `open-configured-store`, and the
                 verbs, the consolidator, the activator and the block all read
                 that instance from hive-spi.working-memory.registry."}
  open-stores
  (atom {}))

(defn canonical-path
  "PATH as a canonical absolute path, or PATH unchanged when it cannot be."
  [path]
  (try (.getCanonicalPath (java.io.File. (str path)))
       (catch Exception _ (str path))))

(defn open-configured-store
  "The ONE store CONFIG names in this JVM, opened through the soft-resolved
   hive-working-memory.config/open-store on first use and reused afterwards
   (keyed by the canonical :path); nil (with the reason logged) when CONFIG is
   absent, the module is absent, or opening fails."
  [config]
  (when (map? config)
    (let [k (canonical-path (:path config))]
      (or (get @open-stores k)
          (locking open-stores
            (or (get @open-stores k)
                (if-let [open (host/resolve-var 'hive-working-memory.config/open-store)]
                  (try (let [s (open (assoc config :path k))]
                         (when s (swap! open-stores assoc k s))
                         s)
                       (catch Throwable t
                         (log/warn t "working-memory: open-store failed; no store installed")
                         nil))
                  (do (log/warn "working-memory: config present but hive-working-memory.config/open-store is not on the classpath")
                      nil))))))))

(defn install-ports!
  "Install STORE (when not nil), the consolidator and the activator into
   hive-spi.working-memory.registry, and register the block. Returns what
   was installed."
  [store]
  (when store (wm-registry/set-store! store))
  (wm-registry/set-consolidator! (consolidation/consolidator (consolidation-deps)))
  (wm-registry/set-activator! (activation/activator (activation-deps)))
  (block/set-visible! block-visible?)
  (ext/register! block/extension-key block/emitter)
  {:status :installed :registry (wm-registry/registry-status) :block block/extension-key})

(defonce ^{:doc "What install! put in place, so uninstall! takes back exactly that:
                 {:path canonical-path-opened-or-nil :store-owned? bool :ports? bool}."}
  installed
  (atom nil))

(defn- config-change
  "The refusal when the configured path differs from the store this addon
   opened, or nil."
  [config]
  (let [had (:path @installed)
        now (when (map? config) (canonical-path (:path config)))]
    (when (and had (not= had now))
      {:status :config-changed :subdomain "workspace" :config-path config-path
       :message (str "working-memory: the configured store path changed from " had " to " (or now "nothing")
                     "; the open store is kept. Run hive-knowledge.working-memory.addon/uninstall! "
                     "(or reload the hive.knowledge addon) to switch.")})))

(defn install!
  "Contribute the `workspace` subdomain to the memory tool and, when a store
   is installed or configured, install the ports and the block. Idempotent.
   Answers {:status :installed ..}, {:status :no-store ..}, or
   {:status :config-changed :message ..} when the configured path no longer
   names the store this addon opened (nothing is reopened; uninstall! first)."
  []
  (addon-cmds/contribute! "memory" contributor contribution)
  (let [config (get-in-config config-path)
        verbs  (vec (map name (keys (:handler (get contribution "workspace")))))]
    (if-let [changed (config-change config)]
      (do (log/warn (:message changed)) (assoc changed :verbs verbs))
      (let [foreign? (and (wm-registry/store-set?) (not (:store-owned? @installed)))
            store    (if (wm-registry/store-set?) (wm-registry/get-store) (open-configured-store config))]
        (if store
          (let [owned? (and (not foreign?) (map? config))
                r (install-ports! (when-not (wm-registry/store-set?) store))]
            (reset! installed {:path (when owned? (canonical-path (:path config)))
                               :store-owned? owned? :ports? true})
            (log/info "working-memory: installed store, consolidator, activator and :block/workspace")
            (assoc r :subdomain "workspace" :verbs verbs))
          (do (log/info "working-memory: no store configured at" config-path "; `workspace` verbs answer :no-store")
              {:status :no-store :subdomain "workspace" :verbs verbs :config-path config-path}))))))

(defn uninstall!
  "Take back what install! contributed: retract the `workspace` subdomain,
   deregister the block and its scope gate, clear the consolidator and the
   activator, and when this addon opened the store, clear it from the
   registry and CLOSE every handle it opened (soft-resolved
   hive-working-memory.config/close-store!). A store some other owner
   installed is left in place. Idempotent; answers {:status :uninstalled ..}."
  []
  (let [{:keys [store-owned? ports?]} @installed
        stores (vals @open-stores)
        close  (host/resolve-var 'hive-working-memory.config/close-store!)]
    (try (addon-cmds/retract! "memory" contributor)
         (catch Throwable t (log/warn t "working-memory: retract failed")))
    (when ports?
      (try (ext/deregister! block/extension-key) (catch Throwable _ nil))
      (block/set-visible! nil)
      (wm-registry/clear-consolidator!)
      (wm-registry/clear-activator!))
    (when store-owned? (wm-registry/clear-store!))
    (doseq [s stores]
      (try (when close (close s))
           (catch Throwable t (log/warn t "working-memory: close-store! failed"))))
    (reset! open-stores {})
    (reset! installed nil)
    (log/info "working-memory: uninstalled; closed" (count stores) "store handle(s)")
    {:status :uninstalled :closed (count stores)}))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Workspace
  [:maybe [:map [:kind [:enum :card :plan]] [:tags [:vector :any]]]])

(m/=> resolve-workspace [:=> [:cat :string] Workspace])
(m/=> link-edge! [:=> [:cat :string :string :keyword] [:maybe :string]])
(m/=> edges-of [:=> [:cat :string] [:vector :map]])
(m/=> consolidation-deps [:=> [:cat] consolidation/Deps])
(m/=> activation-deps [:=> [:cat] activation/Deps])
(m/=> caller-of [:=> [:cat :map] [:map [:agent :string]]])
(m/=> live-ctx [:=> [:cat :map] verbs/Ctx])
(m/=> handlers [:function [:=> [:cat] :map] [:=> [:cat ifn?] :map]])
(m/=> open-configured-store [:=> [:cat :any] :any])
(m/=> install-ports! [:=> [:cat :any] [:map [:status [:= :installed]]]])
(m/=> install! [:=> [:cat] [:map [:status [:enum :installed :no-store]] [:subdomain [:= "workspace"]]]])
