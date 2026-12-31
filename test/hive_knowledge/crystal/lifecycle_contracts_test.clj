(ns hive-knowledge.crystal.lifecycle-contracts-test
  "Trifecta facets + contract-coverage gate for the crystal lifecycle stratum:
   session, summarize, synthesis, claims, hooks and tools.

   Property + mutation facets are synthesized from the m/=> schemas with
   `deftrifecta-from-schema`; each :rel is written from the docstring. The
   effectful surface (LLM synthesis, claim persistence, KG/memory cycles) runs
   under malli instrumentation against stub ports, so a contract that drifts
   from the real shape fails here. The last test is the contract-coverage gate
   over the whole crystal directory."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-schemas.coverage :as cov]
            [hive-schemas.test :as hst]
            [hive-knowledge.catchup.resolve :as resolve]
            [hive-knowledge.crystal.claims :as claims]
            [hive-knowledge.crystal.core :as core]
            [hive-knowledge.crystal.hooks :as hooks]
            [hive-knowledge.crystal.lifecycle-budget :as lb]
            [hive-knowledge.crystal.lifecycle-schema :as ls]
            [hive-knowledge.graph.lifecycle-index :as li]
            [hive-knowledge.crystal.session :as session]
            [hive-knowledge.crystal.summarize :as summarize]
            [hive-knowledge.crystal.synthesis :as synth]
            [hive-knowledge.crystal.tools :as tools]
            [hive-knowledge.graph.emergence :as emergence]
            [hive-knowledge.graph.edge-reader :as er]
            [hive-knowledge.init :as init]
            [malli.core :as m]
            [malli.instrument :as mi]))

;; =============================================================================
;; Generators' vocabulary
;; =============================================================================

(def ^:private Tag [:enum "session:2026-01-01" "session:x" "other" "session:" "sess"])

(def ^:private GenNote
  [:or
   [:map
    [:content {:optional true} [:maybe [:enum "" "  " "line one\nline two" "x"]]]
    [:title {:optional true} [:maybe [:enum "" " " "Fix bug" "T"]]]
    [:tags {:optional true} [:vector [:enum "completed-task" "other"]]]]
   [:enum "not-a-map"]
   :nil])

(def ^:private Provider [:enum :venice :kimi :openrouter])

;; =============================================================================
;; Pure facets — session
;; =============================================================================

(hst/deftrifecta-from-schema extract-session-from-tags-law
  hive-knowledge.crystal.session/extract-session-from-tags
  {:in        [:vector Tag]
   :out       [:maybe :string]
   :rel       (fn [tags out]
                (let [hit (first (filter #(str/starts-with? % "session:") tags))]
                  (= out (some-> hit (subs 8)))))
   :num-tests 100})

(defn- timing-of [[s e]] (session/session-timing-metadata s e))

(hst/deftrifecta-from-schema session-timing-law
  hive-knowledge.crystal.lifecycle-contracts-test/timing-of
  {:in        [:tuple [:maybe ls/Instant] ls/Instant]
   :out       ls/SessionTiming
   :rel       (fn [[s e] out]
                (and (= (:session-end out) (str e))
                     (= (:session-start out) (some-> s str))
                     (= (:duration-minutes out)
                        (if s (.between java.time.temporal.ChronoUnit/MINUTES s e) 0))))
   :num-tests 100})

;; =============================================================================
;; Pure facets — summarize
;; =============================================================================

(hst/deftrifecta-from-schema note-summary-lines-law
  hive-knowledge.crystal.summarize/note-summary-lines
  {:in        [:vector GenNote]
   :out       [:vector :string]
   :rel       (fn [notes out]
                (and (every? #(str/starts-with? % "- ") out)
                     (<= (count out) (count (summarize/summarizable-notes notes)))
                     (not-any? #{"- (no content)" "- (empty)"} out)))
   :num-tests 100})

(hst/deftrifecta-from-schema extract-shouts-law
  hive-knowledge.crystal.summarize/extract-shouts
  {:in        [:or :nil
               [:map [:hivemind-messages [:maybe [:vector [:enum "s1" "s2"]]]]]
               [:vector [:enum "s1" "s2"]]
               [:map [:other :int]]]
   :out       [:vector :any]
   :rel       (fn [in out]
                (= out (cond (nil? in) []
                             (and (map? in) (contains? in :hivemind-messages))
                             (vec (or (:hivemind-messages in) []))
                             (sequential? in) (vec in)
                             :else [])))
   :num-tests 100})

(defn- built [[h n c s]] (summarize/build-synthesis-input h n c s))

(hst/deftrifecta-from-schema build-synthesis-input-law
  hive-knowledge.crystal.lifecycle-contracts-test/built
  {:in        [:tuple [:maybe [:map [:project-id {:optional true} [:enum "p1"]]
                               [:completed-tasks {:optional true} [:vector [:enum "t"]]]]]
               [:vector [:map [:content [:enum "n"]]]]
               [:vector [:enum "c"]]
               [:vector [:enum "s"]]]
   :out       ls/SynthesisInput
   :rel       (fn [[h n c s] out]
                (and (= n (:progress-notes out)) (= c (:git-commits out))
                     (= s (:hivemind-messages out))
                     (= (vec (:completed-tasks h)) (:completed-tasks out))
                     (= (:project-id h) (:project-id out))))
   :num-tests 100})

(hst/deftrifecta-from-schema mechanical-memory-summary-law
  hive-knowledge.crystal.summarize/mechanical-memory-summary
  {:in        [:map [:created [:maybe [:int {:min 0 :max 5}]]]
               [:accessed [:maybe [:int {:min 0 :max 5}]]]]
   :out       [:maybe ls/MemoryNote]
   :rel       (fn [{:keys [created accessed]} out]
                (= (some? out) (pos? (+ (or created 0) (or accessed 0)))))
   :num-tests 100})

;; =============================================================================
;; Pure facets — synthesis
;; =============================================================================

(defn- next-of [[models failed?]] (synth/next-synthesis-models models failed?))

(hst/deftrifecta-from-schema next-synthesis-models-law
  hive-knowledge.crystal.lifecycle-contracts-test/next-of
  {:in        [:tuple [:vector {:min 1 :max 4} [:tuple Provider [:enum "a" "b"]]] :boolean]
   :out       [:maybe [:sequential ls/ModelEntry]]
   :rel       (fn [[models failed?] out]
                (let [p (ffirst models)]
                  (= (vec out)
                     (vec (if failed?
                            (remove #(= p (first %)) (rest models))
                            (rest models))))))
   :num-tests 100})

(hst/deftrifecta-from-schema format-entry-preview-line-law
  hive-knowledge.crystal.synthesis/format-entry-preview-line
  {:in        [:maybe [:map [:id {:optional true} [:enum "m1"]]
                       [:content {:optional true} [:maybe :string]]]]
   :out       :string
   :rel       (fn [e out]
                (and (str/starts-with? out (str "- [" (or (:id e) "?") "] "))
                     (<= (count out) (+ 6 (count (or (:id e) "?")) 150))))
   :num-tests 100})

;; =============================================================================
;; Pure facets — claims
;; =============================================================================

(hst/deftrifecta-from-schema placeholder-claim-set-law
  hive-knowledge.crystal.claims/placeholder-claim-set?
  {:in        [:maybe [:map [:tags {:optional true}
                             [:vector [:enum "claim-set" "parent-kind:placeholder"
                                       "parent-kind:canonical"]]]]]
   :out       :boolean
   :rel       (fn [e out] (= out (boolean (some #{"parent-kind:placeholder"} (:tags e)))))
   :num-tests 100})

;; =============================================================================
;; Effectful surface — under malli instrumentation, stubbed host
;; =============================================================================

(def ^:private crystal-nses
  '[hive-knowledge.crystal.session hive-knowledge.crystal.summarize
    hive-knowledge.crystal.synthesis hive-knowledge.crystal.claims
    hive-knowledge.crystal.hooks hive-knowledge.crystal.tools
    hive-knowledge.crystal.core])

(defmacro ^:private instrumented
  "Run body with every crystal lifecycle contract instrumented; collect violations."
  [& body]
  `(let [viol# (atom [])
         data# (select-keys (m/function-schemas) crystal-nses)]
     (mi/instrument! {:data data# :report (fn [t# d#] (swap! viol# conj [t# (:fn-name d#)]))})
     (try ~@body
          @viol#
          (finally (mi/unstrument! {:data data#})))))

(def ^:private claims-edn
  "[{:claim/type :decision :claim/title \"Use venice\" :claim/section :key-decisions}]")

(defn- deps-answering [content]
  {:models      [[:venice "a"]]
   :backend-for identity
   :chat        (fn [_ _ _] {:type :text :content content})
   :claims-fn   (fn [& _] nil)
   :get-memory-entry (fn [id] {:id id :content "body" :type "note"})})

(def ^:private dead-deps
  {:models [[:venice "a"]] :backend-for (constantly nil) :chat (fn [& _] nil)})

(def ^:private stub-edges
  [{:id "e1" :from "a" :to "b" :relation :co-accessed :confidence 0.9}
   {:id "e2" :from "b" :to "c" :relation :co-accessed :confidence 0.2}])

(def ^:private stub-kg
  {:check-edge-exists      (fn [from _to _rel] (= from "x"))
   :add-edge               (fn [_] "new-edge")
   :get-edges-by-relation  (fn [_rel _scope] stub-edges)
   :remove-edge            (fn [_] true)
   :update-edge-confidence (fn [_ _] true)})

(def ^:private old (java.util.Date. 0))

(def ^:private stub-reader
  (reify er/IEdgeReader
    (-scoped [_ _] [{:id "s1" :relation :implements :confidence 0.5 :last-verified old}
                    {:id "s2" :relation :co-accessed :confidence 0.12 :last-verified old}
                    {:id "s3" :relation :co-accessed :confidence 0.9
                     :last-verified (java.util.Date.)}])
    (-limited [_ _] [])
    (-from [_ ids] (zipmap ids (repeat [])))
    (-to [_ ids] (zipmap ids (repeat [])))))

(def ^:private stub-index-rows
  "Promotion: e1 promotable, e2 below. Decay: s2 prunes, s1 (:implements)
   is never touched, s3 is the first fresh row and ends the walk."
  [{:db/eid 1 :kg-edge/id "s1" :kg-edge/relation :implements :kg-edge/confidence 0.5
    :kg-edge/scope "p" :kg-edge/last-verified old}
   {:db/eid 2 :kg-edge/id "s2" :kg-edge/relation :co-accessed :kg-edge/confidence 0.12
    :kg-edge/scope "p" :kg-edge/from "x1" :kg-edge/to "y1" :kg-edge/last-verified old}
   {:db/eid 3 :kg-edge/id "e2" :kg-edge/relation :co-accessed :kg-edge/confidence 0.2
    :kg-edge/scope "p" :kg-edge/from "b" :kg-edge/to "c" :kg-edge/last-verified (java.util.Date. 1)}
   {:db/eid 4 :kg-edge/id "s3" :kg-edge/relation :co-accessed :kg-edge/confidence 0.9
    :kg-edge/scope "p" :kg-edge/from "a" :kg-edge/to "b" :kg-edge/last-verified (java.util.Date.)}])

(def ^:private stub-index
  (li/db-lifecycle-index
   (constantly nil)
   {:update-confidence! (fn [_ _] true) :remove-edge! (fn [_] true)
    :edge-exists? (fn [from _ _] (= from "x")) :add-edge! (fn [_] "new-edge")}))

(def ^:private stub-lifecycle-index
  (reify li/ILifecycleIndex
    (-rows-after [_ cursor limit]
      (->> stub-index-rows
           (filter #(let [[ms e] (lb/row-cursor %)] (li/after-cursor? cursor ms e)))
           (take limit) vec))
    (-row-count [_] (count stub-index-rows))
    (-update-confidence! [_ id c] (li/-update-confidence! stub-index id c))
    (-remove-edge! [_ id] (li/-remove-edge! stub-index id))
    (-edge-exists? [_ f t r] (li/-edge-exists? stub-index f t r))
    (-add-edge! [_ e] (li/-add-edge! stub-index e))))

(def ^:private placeholder-entry
  {:id "cs1" :tags ["claim-set" "parent:sess-1" "parent-kind:placeholder"]
   :content "{:claims [{:claim/title \"Use venice\"}]}"})

(defn- stub-resolve [sym]
  (case sym
    hive-mcp.vectordb.facade/index-memory-entry!   (fn [_] "cs-new")
    hive-mcp.vectordb.facade/query-entries         (fn [& _] [placeholder-entry])
    hive-mcp.knowledge-graph.edges/find-edge       (fn [& _] nil)
    hive-mcp.knowledge-graph.edges/add-edge!       (fn [_] "edge-1")
    hive-mcp.knowledge-graph.edges/remove-edge!    (fn [_] true)
    hive-mcp.tools.memory.crud.retrieve/handle-update-tags (fn [_] {:ok true})
    nil))

(deftest crystal-lifecycle-contracts-hold-on-the-real-paths
  (let [viol
        (instrumented
         (with-redefs [resolve/try-resolve-sym stub-resolve
                       init/get-kg-impl        (constantly stub-kg)
                       init/embedding-configured? (constantly false)
                       init/cleanup-expired!   (constantly {:count 2 :deleted-ids ["x" "y"]})
                       init/get-chroma-impl    (constantly {:query-entries (fn [& _] [{:id "m1"} {:id "m2"}])
                                                            :update-entry  (fn [& _] true)})
                       init/get-scope-impl     (constantly {:matches-scope?         (fn [e _] (= "m1" (:id e)))
                                                            :make-scope-tag         (fn [p] (str "scope:" p))
                                                            :get-current-project-id (fn [_] "p")})
                       init/get-decay-impl     (constantly {:apply-decay (fn [e _] {:id (:id e)})})
                       emergence/detect-and-create! (constantly {:detected 0 :created 0})]
          (with-redefs-fn {#'tools/resolve-add-edge! (constantly (fn [_] "edge-1"))}
           (fn []
           (binding [er/*edge-reader* stub-reader]
             (testing "session"
               (session/reset-session-start! "lifecycle-test")
               (is (re-matches #"\d{4}-\d{2}-\d{2}" (session/session-id)))
               (is (= "session:d" (session/session-tag "d")))
               (is (= "d" (session/extract-session-from-tags ["x" "session:d"])))
               (let [t (session/record-session-start! "lifecycle-test")]
                 (is (= t (session/record-session-start! "lifecycle-test")) "idempotent per agent")
                 (is (= t (session/get-session-start "lifecycle-test"))))
               (is (map? (session/reset-session-start! "lifecycle-test")))
               (is (= 0 (:duration-minutes (core/session-timing-metadata nil (java.time.Instant/now))))))
             (testing "summarize"
               (is (str/includes? (:content (summarize/task-to-progress-note {:title "T"})) "Completed: T"))
               (is (= "(no content)" (summarize/extract-content-summary nil)))
               (is (= "T" (summarize/extract-content-summary {:title "T"})))
               (is (nil? (summarize/mechanical-session-summary [] [])))
               (is (some? (summarize/mechanical-session-summary [{:title "T"}] ["c1"])))
               (is (= [] (summarize/normalize-notes nil)))
               (is (= ["c"] (summarize/normalize-commits '("c"))))
               (is (nil? (summarize/meaningful-content? [] [] [])))
               (is (map? (summarize/enrich-harvested-context {:project-id "p"})))
               (is (= :note (:type (summarize/summarize-session-progress [{:title "T"}] ["c"] nil))))
               (is (nil? (summarize/summarize-memory-activity {:created 0 :accessed 0})))
               (is (some? (core/summarize-memory-activity {:created 1 :accessed 1}))))
             (testing "synthesis"
               (is (= [:venice "flash"] (synth/provider-model :openrouter "venice:flash")))
               (is (nil? (synth/backend-for nil "m")))
               (is (string? (synth/primary-model)))
               (is (vector? (:models (synth/host-synthesis-deps))))
               (is (= "ok" (:content (synth/run-synthesis (deps-answering "ok") [{:role "user" :content "q"}] []))))
               (is (nil? (synth/run-synthesis dead-deps [{:role "user" :content "q"}] [])))
               (is (str/starts-with? (synth/format-memory-entry-line {:id "m" :type "note" :content "c"}) "- [m] (note)"))
               (is (= :note (:type (synth/skipped-wrap-entry {:memory-ids-created [{:id "m1"}]} "s" (constantly "session:s")))))
               (let [w (synth/synthesize-wrap (deps-answering "insight") {:memory-ids-accessed ["m1"]} "s" (constantly "session:s"))]
                 (is (str/includes? (:content w) "insight"))
                 (is (= "a" (get-in w [:synthesis-meta :model]))))
               (is (nil? (synth/synthesize-wrap dead-deps {} "s" (constantly "session:s"))))
               (is (= "brief" (:synthesis (synth/synthesize-catchup (deps-answering "brief") {:axioms [{:id "a1" :content "x"}]}))))
               (is (nil? (synth/synthesize-catchup dead-deps {}))))
             (testing "claims"
               (is (= 1 (count (claims/extract-claims "wrap" "w1" (deps-answering claims-edn)))))
               (is (= [] (claims/extract-claims "wrap" "w1" dead-deps)))
               (is (= "cs-new" (claims/persist-claim-set! "w1" [{:claim/title "x"}] "p")))
               (is (nil? (claims/persist-claim-set! "w1" [] "p")))
               (is (= 0 (claims/emit-supersedes! [{:claim/title "x"}] "p" "w2"))
                   "no reconciler on the classpath: never invents resolution evidence")
               (is (true? (claims/placeholder-tag? "parent-kind:placeholder")))
               (is (= [placeholder-entry] (claims/find-placeholder-claim-sets "p" {:limit 5})))
               (let [r (claims/rewrite-claim-set-parent! placeholder-entry "wrap-1" "p")]
                 (is (true? (:rewritten? r)))
                 (is (= "sess-1" (:old-wrap-id r))))
               (is (= :no-claim-set-id (:reason (claims/rewrite-claim-set-parent! {} "w" "p"))))
               (is (= 1 (:rewritten (claims/rewrite-placeholder-claim-sets-for-session! "sess-1" "wrap-1" "p"))))
               (is (nil? (with-redefs [claims/extract-claims (fn [& _] [])]
                           (claims/extract-and-persist-claims! "wrap" "w1" "p")))))
             (testing "hooks"
               (binding [li/*lifecycle-index* stub-lifecycle-index]
                 (reset! @#'hooks/walk-state {})
                 (is (= {:promoted 1 :skipped 0 :below 2 :errors 0 :evaluated 1
                         :scanned 4 :remaining 0 :done? true :cursor nil}
                        (hooks/process-promotions {:scope "p" :threshold 0.9})))
                 (is (= {:decayed 1 :pruned 1 :fresh 1 :errors 0 :evaluated 2
                         :scanned 3 :remaining 0 :done? true :cursor nil}
                        (hooks/process-decay {:scope "p"}))
                     "D2: only :co-accessed edges decay; s1 (:implements) untouched, s3 fresh"))
               (is (= "chroma-not-configured"
                      (get-in (hooks/process-cross-pollination {}) [:ok :error])))
               (is (= {:decayed 1 :expired 2 :total-scanned 1 :error nil}
                      (:ok (hooks/process-memory-decay {:limit 5}))))))
             (testing "tools"
               (let [r (tools/build-crystal-edges
                        {:summary-id "s"
                         :harvested {:progress-notes [{:id "n1"}]
                                     :memory-ids-created [{:id "m1"}]
                                     :memory-ids-accessed ["s" "n1" "m9"]}
                         :project-id "p" :agent-id "a"})]
                 (is (false? (:capped? r)))
                 (is (= 3 (:total-edges r)) "n1, m1 derived-from; m9 co-accessed; s and n1 are never re-linked")
                 (is (= 1 (get-in r [:co-accessed :created-count])))))))))]
    (is (empty? viol) (str "contract violations: " (pr-str viol)))))

;; =============================================================================
;; Contract coverage gate
;; =============================================================================

(cov/deftest-contract-coverage crystal-lifecycle-is-contracted
  {:paths  ["src/hive_knowledge/crystal"]
   :exempt {}})
