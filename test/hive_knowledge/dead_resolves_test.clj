(ns hive-knowledge.dead-resolves-test
  "One test per run-time resolve that named a hive-mcp symbol which does not
   exist (kanban [HK-DEAD-RESOLVES], report 20261208200031-52450025). Each
   drives the feature through its current seam with an in-memory double and
   asserts it did the work; the degradation tests assert that a missing seam
   is counted, never a silent success."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.registry.commands :as addon-cmds]
            [hive-knowledge.catchup.resolve :as catchup-resolve]
            [hive-knowledge.enrichment.collectors.references :as refs]
            [hive-knowledge.enrichment.data :as data]
            [hive-knowledge.enrichment.envelope :as envelope]
            [hive-knowledge.enrichment.promoters.context :as prom-context]
            [hive-knowledge.host.degrade :as degrade]
            [hive-knowledge.host.embedding :as embedding]
            [hive-knowledge.init :as init]
            [hive-knowledge.kanban.context-for-task.adapters :as adapters]
            [hive-knowledge.kanban.context-for-task.ports :as p]
            [hive-knowledge.kanban.enrichment :as enrichment]
            [hive-knowledge.kanban.epic :as epic]
            [hive-knowledge.kanban.lifecycle :as lifecycle]
            [hive-knowledge.kanban.milestone :as milestone]
            [hive-knowledge.lifecycle.kg-shutdown :as kg-shutdown]
            [hive-knowledge.lsp-inference.persist :as persist]
            [hive-knowledge.memory.proximum-context :as px-ctx]
            [hive-mcp.channel.context-store :as ctx-store]
            [hive-mcp.embeddings.active :as active]
            [hive-spi.embeddings.ports :as emb-ports]
            [hive-spi.kanban.registry :as kanban-registry]
            [hive-spi.kanban.stub :as kanban-stub]
            [hive-spi.memory.ports]
            [hive-spi.memory.registry :as mem-registry]
            [hive-spi.memory.stub :as mem-stub]))

;; =============================================================================
;; Fixtures: the kanban port, the memory store registry and the embedding
;; provider are process globals; each test gets them clean and puts them back.
;; =============================================================================

(defn- isolate [f]
  (let [kanban   (into {} (for [port [:IKanbanRead :IKanbanWrite]
                                :when (kanban-registry/registered? port)]
                            [port (kanban-registry/provider port)]))
        stores   (mem-registry/registered-stores)
        provider (active/get-embedding-provider)]
    (kanban-registry/reset-providers!)
    (mem-registry/reset-registry!)
    (active/set-embedding-provider! nil)
    (degrade/reset-counts!)
    (try (f)
         (finally
           (kanban-registry/reset-providers!)
           (doseq [[port impl] kanban] (kanban-registry/register! port impl))
           (mem-registry/reset-registry!)
           (doseq [[k s] stores] (mem-registry/register-store! k s))
           (active/set-embedding-provider! provider)
           (degrade/reset-counts!)))))

(use-fixtures :each isolate)

(defn- board! [tasks]
  (kanban-stub/install! (kanban-stub/recording-kanban tasks)))

(defn- toy-embedder
  "text -> a 3-vector that separates the words alpha and beta."
  [text]
  [(if (str/includes? (str text) "alpha") 1.0 0.0)
   (if (str/includes? (str text) "beta") 1.0 0.0)
   0.01])

(defn- memory-store! []
  (let [s (mem-stub/create-store {:embedder toy-embedder})]
    (mem-registry/register-store! :default s)
    s))

(def ^:private toy-provider
  (reify emb-ports/EmbeddingProvider
    (embed-text [_ text] (toy-embedder text))
    (embed-batch [_ texts] (mapv toy-embedder texts))
    (embedding-dimension [_] 3)))

;; =============================================================================
;; Items 1-2: kanban reads go through the hive-spi kanban port; memory queries
;; through hive-mcp.vectordb.facade.
;; =============================================================================

(deftest epic-is-read-from-the-kanban-port
  (board! [{:id "e-1" :title "epic" :status "todo" :tags ["kanban" "epic"]}])
  (is (= :task/epic (:adt/variant (#'lifecycle/resolve-task-kind "e-1")))
      "an epic card must classify as epic, so the cascade can trigger"))

(deftest milestone-progress-reads-child-status-and-title-from-the-port
  (board! [{:id "m-1" :title "Milestone one" :status "inprogress" :tags ["kanban" "milestone"]}
           {:id "c-1" :title "a" :status "done" :tags ["kanban"]}
           {:id "c-2" :title "b" :status "todo" :tags ["kanban"]}])
  (with-redefs [epic/find-child-task-ids (constantly ["c-1" "c-2"])]
    (let [progress (milestone/milestone-progress "m-1")]
      (is (= 1 (:done progress)))
      (is (= 2 (:total progress)))
      (is (= "Milestone one" (:title progress))))))

(deftest capture-pre-done-reads-the-task
  (board! [{:id "t-1" :title "ship" :status "inreview" :tags ["kanban"]}])
  ;; the KG edge capture is stubbed: the test must never open the host's KG store
  (with-redefs [enrichment/capture-kg-edges (constantly {:outgoing [] :incoming []})]
    (is (= "t-1" (:id (:entry (enrichment/capture-pre-done! "t-1")))))))

(deftest context-for-task-reads-the-task-from-the-port
  (board! [{:id "t-1" :title "ship it" :description "now" :status "todo"
            :tags ["kanban" "scope:project:p"]}])
  (let [entry (p/get-entry (adapters/->resolve-kg-facade-adapter) "t-1")]
    (is (= "t-1" (:id entry)))
    (is (= "ship it" (get-in entry [:content :title])))
    (is (some #{"scope:project:p"} (:tags entry)))))

(deftest a-kanban-read-without-a-provider-is-counted
  (is (= :task/regular (:adt/variant (#'lifecycle/resolve-task-kind "t-1"))))
  (is (pos? (degrade/count-of :kanban/read-port))))

(deftest enrichment-queries-decisions-through-the-memory-facade
  (let [s (memory-store!)]
    (hive-spi.memory.ports/add-entry! s {:id "d-1" :type "decision" :content "alpha" :tags [] :project-id "p"})
    (is (= ["d-1"] (mapv :id (#'enrichment/query-recent-decisions "p"))))))

(deftest promoter-queries-entries-through-the-memory-facade
  (let [s (memory-store!)]
    (hive-spi.memory.ports/add-entry! s {:id "a-1" :type "axiom" :content "alpha" :tags [] :project-id "p"})
    (is (= ["a-1"] (mapv :id (#'prom-context/query-entries-by-type :axiom "p" 10))))))

;; =============================================================================
;; Item 4: LSP inference persistence finds entries by semantic search.
;; =============================================================================

(deftest persist-finds-protocol-entries-by-search
  (let [s     (memory-store!)
        edges (atom [])]
    (hive-spi.memory.ports/add-entry! s {:id "e-a" :type "note" :content "alpha" :tags []})
    (hive-spi.memory.ports/add-entry! s {:id "e-b" :type "note" :content "beta" :tags []})
    (with-redefs [persist/add-memory-entry! (constantly "note-1")
                  persist/add-kg-edge!      (fn [edge _] (swap! edges conj edge) "edge-1")]
      (let [out (persist/sync-protocol-graph!
                 {:protocols [{:name "P"}]
                  :edges     [{:from-key "alpha" :to-key "beta" :relation :implements}]}
                 "p")]
        (is (= 1 (:edges-created out)))
        (is (= [["e-a" "e-b"]] (mapv (juxt :from :to) @edges)))))))

;; =============================================================================
;; Item 5: catchup entry lookup has no chroma fallback; a missing resolver is
;; counted.
;; =============================================================================

(deftest catchup-entry-lookup-reads-through-the-facade
  (let [s (memory-store!)]
    (hive-spi.memory.ports/add-entry! s {:id "x-1" :type "note" :content "alpha" :tags []})
    (is (= "x-1" (:id (catchup-resolve/get-memory-entry "x-1"))))))

;; =============================================================================
;; Items 6-7: embedding goes through the host's embedding provider.
;; =============================================================================

(deftest embed-text-uses-the-host-embedding-provider
  (active/set-embedding-provider! toy-provider)
  (is (= [1.0 0.0 0.01] (vec (embedding/embed-text "alpha"))))
  (is (= [1.0 0.0 0.01] (vec (init/embed-text "alpha")))))

(deftest embed-text-without-a-provider-is-counted
  (is (nil? (embedding/embed-text "alpha")))
  (is (pos? (degrade/count-of :embedding/no-provider))))

;; =============================================================================
;; Item 8: datahike norms register with the hive-datahike addon.
;; =============================================================================

(deftest kg-norms-register-with-hive-datahike
  (let [seen (atom [])]
    (with-redefs [init/resolve-norms-registrar
                  (fn [] (fn [path] (swap! seen conj path)))]
      (is (= :registered (init/register-kg-norms!)))
      (is (= ["hive_knowledge/norms/kg"] @seen))))
  (testing "the registrar is the hive-datahike addon's"
    (is (= 'hive-datahike.kg.store/register-norms! init/norms-registrar-sym)))
  (testing "no registrar: counted, and the answer says so"
    (with-redefs [init/resolve-norms-registrar (constantly nil)]
      (is (= :degraded (init/register-kg-norms!)))
      (is (pos? (degrade/count-of :kg/norms-registrar))))))

;; =============================================================================
;; Items 9 and 13: call sites come from the analysis composite's callers/calls
;; commands; outlines from hive-shape.
;; =============================================================================

(defn- with-analysis-commands [f]
  (addon-cmds/contribute!
   "analysis" :dead-resolves-test
   {"callers" {:handler (fn [{:keys [ns var_name]}]
                          {:content [{:type "text"
                                      :text (pr-str {:callers [{:from 'a.caller :from-var 'go
                                                                :filename "a.clj" :row 3}]
                                                     :target {:ns ns :var var_name}})}]})}
    "calls"   {:handler (fn [_]
                          {:content [{:type "text"
                                      :text (pr-str {:calls [{:to 'b.callee :name 'run
                                                              :filename "a.clj" :row 9}]})}]})}})
  (try (f) (finally (addon-cmds/retract! "analysis" :dead-resolves-test))))

(deftest references-collector-reads-the-analysis-composite
  (with-analysis-commands
    (fn []
      (let [seed (data/make-seed {:query "q" :paths ["src"]})
            out  (refs/collect-references seed {:forms [{:type "defn" :name "f" :ns "a.b"
                                                        :complexity {:total 5}}]})]
        (is (= #{["a.caller/go" "a.b/f"] ["a.b/f" "b.callee/run"]}
               (set (map (juxt :caller :callee) out))))))))

(deftest references-collector-without-the-composite-is-counted
  (let [seed (data/make-seed {:query "q" :paths ["src"]})]
    (is (= [] (refs/collect-references seed {:forms [{:type "defn" :name "f" :ns "a.b"
                                                     :complexity {:total 5}}]})))
    (is (pos? (degrade/count-of :analysis/callers)))))

(deftest topology-context-outlines-files-and-reads-call-sites
  (with-analysis-commands
    (fn []
      (let [topo (px-ctx/topology-context
                  {:file-paths ["src/hive_knowledge/host/degrade.clj"] :scope "hive-knowledge"})]
        (is (= ["hive-knowledge.host.degrade"] (:namespaces topo)))
        (is (pos? (:functions topo)))
        (is (seq (:call-graph topo)))))))

;; =============================================================================
;; Item 10: enrichment stores its context through the host context store.
;; =============================================================================

(deftest enrichment-context-lands-in-the-context-store
  (let [id (#'envelope/store-in-context! {:summary "s"} ["enrichment"])]
    (is (string? id))
    (is (= {:summary "s"} (:data (ctx-store/context-get id))))))

;; =============================================================================
;; Item 11: KG store shutdown closes through connection/close!.
;; =============================================================================

(deftest kg-shutdown-closes-through-connection-close
  (is (= (requiring-resolve 'hive-mcp.knowledge-graph.connection/close!)
         (#'kg-shutdown/resolve-close-fn))))

;; =============================================================================
;; Item 12: proximum context finds the host's active memory store.
;; =============================================================================

(deftest proximum-context-finds-the-active-store
  (let [s (memory-store!)]
    (is (identical? s (#'px-ctx/get-active-store)))))
