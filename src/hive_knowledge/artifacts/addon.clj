;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.artifacts.addon
  "Addon glue of the artifact registry verbs: what the hive sees of them.

     memory command=\"artifact register\" path=.. lane=.. kind=..
     memory command=\"artifact list\"     lane=..
     memory command=\"artifact verify\"   lane=..
     memory command=\"artifact reap\"     lane=..        (report only)

   No verb deletes a file. Mounted as the `artifact` subdomain of the `memory`
   composite tool, the way hive-ingestor mounts `ingest`: one contribution whose
   handler is a command tree, walked by the host's cli dispatch. Installed by a
   post-init hook, so it lives and dies with the hive.knowledge addon. Every
   host touch is soft; with no host it installs nothing and fails nothing.
   Idempotent.

   PROJECT ROOT. The call's `directory` param names a directory inside the
   project; the root is the nearest directory at or above it (canonical path)
   that holds `.hive-project.edn` or `.git`. With no `directory`, or none of
   those found, the verbs refuse with :no-project-root: the JVM's own working
   directory is never used, because that is the host's checkout, not the
   caller's project. The only artifact root is
   <project root>/.hive/artifacts/<lane>."
  (:require [clojure.string :as str]
            [hive-addon.host :as host]
            [hive-addon.registry.commands :as addon-cmds]
            [hive-knowledge.artifacts.fs-port :as fsp]
            [hive-knowledge.artifacts.record-port :as rec]
            [hive-knowledge.artifacts.verbs :as verbs]
            [hive-spi.memory.registry :as registry]
            [malli.core :as m]
            [taoensso.timbre :as log]))

(def contributor
  "The addon key the subdomain is contributed under (retracted with the addon)."
  :hive-knowledge)

(host/defsoft add-edge!
  'hive-mcp.knowledge-graph.edges/add-edge!
  :absent (constantly nil))

;; =============================================================================
;; Ports, built per call
;; =============================================================================

(defn- reply [v] {:type "text" :text (pr-str v)})

(defn- link-edge!
  "Add a KG edge FROM -> TO, soft: nil when the host has no KG. A failure is
   logged and rethrown so the verb reports its reason."
  [from to relation predicate]
  (try
    (add-edge! {:from from :to to :relation relation :predicate predicate
                :source-type :automated :created-by "hive-knowledge.artifacts"})
    (catch Exception e
      (log/warn e "hive-artifacts: KG edge failed" {:from from :to to})
      (throw e))))

(defn live-ctx
  "The CTX the verbs run with for PARAMS: the active store, the local file
   system, the project root resolved from :directory (nil when it cannot be),
   the wall clock, the host KG and the live schema port."
  [params]
  (let [fs  (fsp/local-fs)
        dir (:directory params)]
    {:store        (when (registry/store-set?) (registry/get-store))
     :fs           fs
     :project-root (when-not (str/blank? (str dir)) (fsp/find-project-root fs (str dir)))
     :now-iso      #(str (java.time.Instant/now))
     :link!        link-edge!
     :schema       (rec/port)
     :trusted-store? verbs/live-trusted-store?}))

(defn- params->verb-params
  "The call params, snake_case as sent, as the verbs read them."
  [{:keys [path lane kind card run duration sensitive]}]
  {:path path :lane lane :kind kind :card card :run run :duration duration
   :sensitive sensitive})

(defn- run-verb
  "Run VERB-FN for PARAMS against CTX-FN's ports; reply as text. {:status
   :no-store} when no memory store is configured."
  [verb-fn ctx-fn params]
  (let [ctx (ctx-fn params)]
    (reply (if (:store ctx)
             (verb-fn ctx (params->verb-params params))
             {:status :no-store}))))

(defn handlers
  "The command tree of the `artifact` subdomain, over CTX-FN (params -> ctx)."
  ([] (handlers live-ctx))
  ([ctx-fn]
   {:register (fn [p] (run-verb verbs/register ctx-fn p))
    :list     (fn [p] (run-verb verbs/list-lane ctx-fn p))
    :verify   (fn [p] (run-verb verbs/verify ctx-fn p))
    :reap     (fn [p] (run-verb verbs/reap ctx-fn p))}))

(def params
  "The call params the subdomain adds to the memory tool's schema."
  {"path"      {:type "string" :description "[artifact register] REQUIRED. Absolute path of a file under <project root>/.hive/artifacts/<lane>/"}
   "lane"      {:type "string" :description "[artifact *] REQUIRED. The lane id, ^[A-Za-z0-9][A-Za-z0-9._-]{0,127}$; tag lane:<id>; the directory is <project root>/.hive/artifacts/<id>/"}
   "kind"      {:type "string" :enum ["screenshot" "transcript" "log" "table" "patch" "data" "report-binary"] :description "[artifact register] REQUIRED. What the file is"}
   "card"      {:type "string" :description "[artifact register] Kanban card the file belongs to (same id syntax as lane); adds a produced-by KG edge"}
   "run"       {:type "string" :description "[artifact register] Run ledger id"}
   "duration"  {:type "string" :enum ["ephemeral" "short" "medium" "long" "permanent"] :description "[artifact register] Retention of the record (default medium)"}
   "sensitive" {:type "boolean" :description "[artifact register] Tag the record sensitive; refused unless the file mode is 600 or 400"}})

(def contribution
  "What `install!` contributes to the memory tool."
  {"artifact"
   {:handler     (handlers)
    :params      params
    :description (str "Registry of swarm work-product files. Subcommands: register (a file under "
                      ".hive/artifacts/<lane>/ becomes a type=artifact record with sha256), list, "
                      "verify (sha drift), reap (REPORT ONLY: names debris candidates, deletes nothing). "
                      "The project root comes from `directory` (nearest .hive-project.edn or .git). Example: "
                      "memory command=\"artifact register\" directory=/repo path=/repo/.hive/artifacts/lane/run.log lane=lane kind=log card=<id>")}})

;; =============================================================================
;; Install
;; =============================================================================

(defn install!
  "Contribute the `artifact` subdomain to the memory tool. Returns what was
   installed. Idempotent: contributing again replaces the previous one."
  []
  (addon-cmds/contribute! "memory" contributor contribution)
  (log/info "hive-artifacts: contributed `artifact` subdomain to the memory tool")
  {:subdomain "artifact" :verbs (vec (map name (keys (:handler (get contribution "artifact")))))})

(m/=> install! [:=> [:cat] [:map [:subdomain [:= "artifact"]] [:verbs [:vector :string]]]])
