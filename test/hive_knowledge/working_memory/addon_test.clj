(ns hive-knowledge.working-memory.addon-test
  "The addon glue: with no store it installs nothing and answers :no-store;
   with one it installs store, consolidator and activator; the configured
   store is opened ONCE per canonical path; the command tree routes every
   verb. No host."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.host :as host]
            [hive-addon.registry.commands :as addon-cmds]
            [hive-knowledge.working-memory.activation :as activation]
            [hive-knowledge.working-memory.addon :as addon]
            [hive-knowledge.working-memory.verbs :as verbs]
            [hive-knowledge.working-memory.block :as block]
            [hive-knowledge.working-memory.consolidation :as cons]
            [hive-spi.working-memory.reference-store :as ref]
            [hive-spi.working-memory.registry :as wm-registry]))

(def ws "20261206145338-62fa303d")

(defn- clean [t]
  (wm-registry/reset-registry!) (block/reset!) (cons/reset-cache!)
  (reset! addon/open-stores {}) (reset! addon/installed nil) (block/set-visible! nil)
  (t)
  (wm-registry/reset-registry!) (block/reset!) (cons/reset-cache!)
  (reset! addon/open-stores {}) (reset! addon/installed nil) (block/set-visible! nil))

(use-fixtures :each clean)

(defn- read-reply [r] (edn/read-string (:text r)))

(deftest no-store-installs-nothing
  (let [contributed (atom nil)]
    (with-redefs [addon-cmds/contribute! (fn [tool who cmds] (reset! contributed [tool who (keys cmds)]))
                  addon/get-in-config (constantly nil)]
      (let [r (addon/install!)]
        (is (= :no-store (:status r)))
        (is (= ["memory" :hive-knowledge ["workspace"]] @contributed) "the verbs are still advertised")
        (is (= {:store false :consolidation false :activation false} (wm-registry/registry-status)))
        (is (= :no-store (:status (read-reply ((:put (addon/handlers)) {:workspace ws :key "k" :claim "x"})))))
        (is (string? (:help (read-reply ((:help (addon/handlers)) {})))) "help needs no store")))))

(deftest config-without-the-module-installs-nothing
  (with-redefs [addon-cmds/contribute! (constantly nil)
                addon/get-in-config (constantly {:backend :datalevin :path "/tmp/wm-x"})
                host/resolve-var (constantly nil)]
    (is (= :no-store (:status (addon/install!))))
    (is (false? (wm-registry/store-set?)))))

(deftest configured-store-is-opened-once-per-canonical-path
  (let [opened (atom [])
        open (fn [cfg] (swap! opened conj (:path cfg)) (ref/make-store))]
    (with-redefs [host/resolve-var (fn [sym] (when (= sym 'hive-working-memory.config/open-store) open))]
      (let [a (addon/open-configured-store {:backend :datalevin :path "/tmp/wm-one/"})
            b (addon/open-configured-store {:backend :datalevin :path "/tmp/wm-one/./"})
            c (addon/open-configured-store {:backend :datalevin :path "/tmp/wm-two"})]
        (is (identical? a b) "one directory, one instance")
        (is (not (identical? a c)))
        (is (= ["/tmp/wm-one" "/tmp/wm-two"] @opened))))
    (testing "install! puts that one instance in the registry, read by every seam"
      (with-redefs [host/resolve-var (fn [sym] (when (= sym 'hive-working-memory.config/open-store) open))
                    addon/get-in-config (constantly {:backend :datalevin :path "/tmp/wm-one"})
                    addon-cmds/contribute! (constantly nil)]
        (let [r (addon/install!)]
          (is (= :installed (:status r)))
          (is (= {:store true :consolidation true :activation true} (:registry r)))
          (is (identical? (get @addon/open-stores "/tmp/wm-one") (wm-registry/get-store)))
          (addon/install!)
          (is (= 2 (count @opened)) "a second install! opens nothing new"))))))

(deftest install-uninstall-install
  (let [opened (atom []) closed (atom []) contributed (atom #{})
        open (fn [cfg] (let [s (ref/make-store)] (swap! opened conj [(:path cfg) s]) s))
        close (fn [s] (swap! closed conj s) nil)
        cfg (atom {:backend :datalevin :path "/tmp/wm-life"})]
    (with-redefs [host/resolve-var (fn [sym] (case sym
                                                hive-working-memory.config/open-store open
                                                hive-working-memory.config/close-store! close
                                                nil))
                  addon/get-in-config (fn [_] @cfg)
                  addon-cmds/contribute! (fn [tool who _] (swap! contributed conj [tool who]))
                  addon-cmds/retract! (fn [tool who] (swap! contributed disj [tool who]))]
      (is (= :installed (:status (addon/install!))))
      (is (= #{["memory" :hive-knowledge]} @contributed))
      (let [s1 (wm-registry/get-store)
            r (addon/uninstall!)]
        (is (= :uninstalled (:status r)))
        (is (= [s1] @closed) "the store handle opened is closed")
        (is (= {:store false :consolidation false :activation false} (wm-registry/registry-status)))
        (is (empty? @addon/open-stores))
        (is (empty? @contributed) "the subdomain is retracted")
        (is (nil? @block/visible-fn))
        (is (= :uninstalled (:status (addon/uninstall!))) "a second uninstall is a no-op")
        (is (= 1 (count @closed))))
      (testing "install again opens a fresh handle"
        (is (= :installed (:status (addon/install!))))
        (is (= 2 (count @opened)))
        (is (not (identical? (second (first @opened)) (wm-registry/get-store)))))
      (testing "a changed config path is refused, never silently ignored"
        (reset! cfg {:backend :datalevin :path "/tmp/wm-other"})
        (let [r (addon/install!)]
          (is (= :config-changed (:status r)))
          (is (re-find #"/tmp/wm-other" (:message r)))
          (is (re-find #"uninstall" (:message r)))
          (is (= 2 (count @opened)) "nothing new opened")))
      (addon/uninstall!))))

(deftest handlers-route-every-verb
  (let [store (ref/make-store)
        ctx-fn (fn [p] (assoc (addon/live-ctx p)
                              :store store
                              :consolidator nil
                              :visible? (constantly true)
                              :resolve-workspace {ws {:kind :card :title "t"}}))
        h (addon/handlers ctx-fn)
        put (read-reply ((:put h) {:workspace ws :key "k" :claim "x" :_caller_id "ling-a"}))]
    (is (:ok? put))
    (is (= "ling-a" (get-in put [:entry :owner :agent])) "the caller is _caller_id")
    (is (= 1 (block/write-count ws)) "the write is noted for the block")
    (is (:ok? (read-reply ((:get h) {:workspace ws :key "k"}))))
    (is (= 1 (:count (read-reply ((:delta h) {:workspace ws :_caller_id "ling-b"})))))
    (is (= {"k" 1} (block/cursor-of "ling-b" ws)) "delta advanced ling-b's server cursor")
    (is (= :wm/no-activator (:error (read-reply ((:activate h) {:workspace ws})))))
    (let [s (read-reply ((:settle h) {:workspace ws :key "k" :expected_revision 1 :_caller_id "ling-a"}))]
      (is (:ok? s))
      (is (= :wm/no-consolidator (get-in s [:consolidation :error]))))
    (is (= :wm/terminal (:error (read-reply ((:abandon h) {:workspace ws :key "k" :expected_revision 2 :reason "r"})))))
    (testing "no _caller_id: the coordinator, as the piggyback middleware names it"
      (is (= {:agent "coordinator"} (addon/caller-of {}))))))

(deftest caller-resolution-order
  (with-redefs [addon/current-caller-id (constantly nil)]
    (is (= {:agent "c-1"} (addon/caller-of {:_caller_id "c-1" :agent_id "ling-x"})))
    (is (= {:agent "ling-x"} (addon/caller-of {:agent_id "ling-x"})) "the headless lane carries only agent_id")
    (is (= {:agent "coordinator"} (addon/caller-of {}))))
  (with-redefs [addon/current-caller-id (constantly "coordinator:ab12")]
    (is (= {:agent "coordinator:ab12"} (addon/caller-of {:agent_id "ling-x"})) "the request ctx wins over agent_id")
    (is (= {:agent "c-1"} (addon/caller-of {:_caller_id "c-1"})))))

(deftest two-headless-lings-on-one-workspace
  (with-redefs [addon/current-caller-id (constantly nil)]
    (let [store (ref/make-store)
          ctx-fn (fn [p] (assoc (addon/live-ctx p)
                                :store store :consolidator nil :visible? (constantly true)
                                :resolve-workspace {ws {:kind :card :title "t"}}))
          h (addon/handlers ctx-fn)
          call (fn [verb p] (read-reply ((verb h) p)))
          a1 (call :put {:workspace ws :key "a-plan" :claim "A works" :agent_id "ling-a"})
          b1 (call :put {:workspace ws :key "b-plan" :claim "B works" :agent_id "ling-b"})]
      (is (= "ling-a" (get-in a1 [:entry :owner :agent])))
      (is (= "ling-b" (get-in b1 [:entry :owner :agent])))
      (block/subscribe! "ling-a" ws {})
      (block/subscribe! "ling-b" ws {})
      (testing "each sees the other's claim in the block, never its own"
        (is (= ["b-plan"] (map :key (:entries (block/emit store "ling-a")))))
        (is (= ["a-plan"] (map :key (:entries (block/emit store "ling-b"))))))
      (testing "distinct server cursors"
        (call :put {:workspace ws :key "a-2" :claim "A more" :agent_id "ling-a"})
        ;; a-2, plus b-plan: the block advanced ling-b's cursor over its own key
        ;; without showing it, and delta returns what the cursor passed unseen
        ;;
        (is (= #{"a-2" "b-plan"} (set (map :key (:entries (call :delta {:workspace ws :agent_id "ling-b"})))))
            "ling-b reads a-2 from its own cursor")
        (is (= {"a-plan" 1 "b-plan" 1 "a-2" 1} (block/cursor-of "ling-b" ws)))
        (is (= {"a-plan" 1 "b-plan" 1} (block/cursor-of "ling-a" ws)) "ling-a's cursor is its own, untouched by ling-b's delta"))
      (testing "a settle by one does not unsubscribe the other"
        (call :settle {:workspace ws :key "b-plan" :expected_revision 1 :agent_id "ling-b"})
        (is (block/subscribed? "ling-a" ws))
        (is (not (block/subscribed? "ling-b" ws)) "ling-b settled its last live key")))))

(deftest delta-returns-the-keys-the-block-passed-unshown
  ;; an earlier bug report: two coordinator sessions share the
  ;; caller id "coordinator". The block advanced the server cursor over the
  ;; other session's keys ("own" by id) without showing them, so `delta`
  ;; answered count 0 while the cursor had moved past keys never seen.
  (with-redefs [addon/current-caller-id (constantly nil)]
    (let [store (ref/make-store)
          ctx-fn (fn [p] (assoc (addon/live-ctx p)
                                :store store :consolidator nil :visible? (constantly true)
                                :resolve-workspace {ws {:kind :card :title "t"}}))
          h (addon/handlers ctx-fn)
          call (fn [verb p] (read-reply ((verb h) p)))]
      (block/subscribe! "coordinator" ws {})
      (doseq [k ["ci-node-tests" "findings" "next"]]
        (call :put {:workspace ws :key k :claim k}))
      (is (nil? (block/emit store "coordinator")) "the block shows nothing: every key reads as own")
      (let [d (call :delta {:workspace ws})]
        (is (= #{"ci-node-tests" "findings" "next"} (set (map :key (:entries d))))
            "delta returns what the cursor was advanced over")
        (is (= 3 (:count d))))
      (is (zero? (:count (call :delta {:workspace ws}))) "read once, then the cursor covers them"))))

(def ^:private plan-id "20261206143613-0dd38bc2")
(def ^:private decision-id "20261206145257-4d70dd37")

(def ^:private entries
  {ws          {:id ws :type "note" :tags ["kanban" "todo" "scope:project:hive"]
                :content {:title "The card" :description "Do it." :task-type "kanban"}}
   plan-id     {:id plan-id :type "plan" :tags ["plan" "scope:project:hive"]
                :content "# PLAN RUN-SPINE-2\nbody of the plan"}
   decision-id {:id decision-id :type "decision" :tags ["scope:project:hive"]
                :content "we decided"}})

(defn- core-kanban-like
  "A kanban read port that answers the way hive-mcp CoreKanban.get-task does:
   ANY memory entry, wrapped as a Task, kanban card or not."
  [id]
  (when-let [e (get entries id)]
    {:id id :title (when (map? (:content e)) (:title (:content e)))
     :description (when (map? (:content e)) (:description (:content e)))
     :tags (:tags e)}))

(deftest resolve-workspace-accepts-only-cards-and-plans
  (let [ports {:kanban-task core-kanban-like :memory-entry entries}]
    (testing "a real card"
      (is (= {:kind :card :title "The card" :description "Do it." :tags ["kanban" "todo" "scope:project:hive"]}
             (addon/resolve-workspace* ports ws))))
    (testing "a plan the kanban port wraps as a Task is still a plan, with its brief"
      (let [r (addon/resolve-workspace* ports plan-id)]
        (is (= :plan (:kind r)))
        (is (= "PLAN RUN-SPINE-2" (:title r)))
        (is (str/includes? (:description r) "body of the plan"))))
    (testing "any other memory entry is not a workspace"
      (is (nil? (addon/resolve-workspace* ports decision-id)))
      (is (= :wm/unknown-workspace
             (:error (verbs/put {:resolve-workspace #(addon/resolve-workspace* ports %)
                                 :store (ref/make-store)}
                                {:workspace decision-id :key "k" :claim "x"})))))
    (testing "no kanban provider: the memory branch alone"
      (is (= :card (:kind (addon/resolve-workspace* {:memory-entry entries} ws))))
      (is (= :plan (:kind (addon/resolve-workspace* {:memory-entry entries} plan-id)))))
    (testing "activate on a plan returns its brief"
      (let [a (activation/activate* {:store (constantly (ref/make-store))
                                     :resolve-workspace #(addon/resolve-workspace* ports %)}
                                    plan-id {})]
        (is (str/starts-with? (:brief a) (str "Plan " plan-id ": PLAN RUN-SPINE-2")))))))

(deftest workspace-visibility-uses-the-memory-read-rule
  (let [rule-args (atom nil)]
    (with-redefs [addon/query-directory (fn [d] (or d "/req/dir"))
                  addon/current-project-id (fn [d] (if (= d "/req/dir") "hive-knowledge" "other"))
                  addon/auto-scope-filter (fn [entries pid desc?]
                                            (reset! rule-args [pid desc?])
                                            (filter #(some (if (= "hive-knowledge" pid)
                                                             #{"scope:project:hive" "scope:project:hive-knowledge"}
                                                             #{(str "scope:project:" pid)})
                                                           (:tags %))
                                                    entries))
                  addon/visible-project-ids (fn [ids] (vec (remove #{"secret"} ids)))]
      (is (addon/workspace-visible? {} {:tags ["kanban" "scope:project:hive"]}))
      (is (= ["hive-knowledge" true] @rule-args) "the caller's project, descendants included, as memory query reads")
      (is (not (addon/workspace-visible? {} {:tags ["kanban" "scope:project:acme"]})))
      (is (not (addon/workspace-visible? {:directory "/elsewhere"} {:tags ["scope:project:hive"]}))
          "an explicit directory is the caller's project")
      (with-redefs [addon/auto-scope-filter (fn [e & _] e)]
        (is (not (addon/workspace-visible? {} {:tags ["scope:project:secret"]})) "an enclaved project is hidden")))))

(deftest resolve-workspace-without-host-is-nil
  (is (nil? (addon/resolve-workspace ws))))
