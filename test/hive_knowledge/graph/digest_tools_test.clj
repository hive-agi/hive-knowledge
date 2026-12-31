;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.graph.digest-tools-test
  "Unit tests for KG supertool routing — especially subgraph smart/raw dispatch.

   Tests the handle-kg public entrypoint to verify:
   1. 'subgraph' command defaults to semantic extraction
   2. 'subgraph' with raw=true proxies to core
   3. 'subgraph-semantic' always calls semantic handler
   4. String→boolean coercion works for 'raw' param
   5. 'subgraph' lives in addon-commands, not core-commands"
  (:require [clojure.test :refer [deftest testing is]]
            [hive-knowledge.graph.digest-tools :as dt]
            [hive-knowledge.graph.navigate.lookup :as lookup]
            [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]))

;; =============================================================================
;; Test Helpers — capture routing decisions
;; =============================================================================

(def ^:dynamic *captured-calls*
  "Atom collecting [handler-name params] calls during test."
  nil)

(defn- capture! [handler-name params]
  (when *captured-calls*
    (swap! *captured-calls* conj [handler-name params])))

;; Stub for hive-mcp core KG handler — records proxy calls
(defn- stub-core-kg-handler [handler-name params]
  (capture! :proxy-to-core (assoc params ::handler handler-name))
  {:type "text" :text "{\"proxied\":true}"})

;; Stub for subgraph extraction — records semantic calls
;; =============================================================================
;; Fixture: Wire stubs via requiring-resolve override
;; =============================================================================

(defn with-stubs [f]
  (binding [*captured-calls* (atom [])]
    ;; Stub the two resolution targets that handle-subgraph uses
    (with-redefs [;; Core proxy target
                  hive-knowledge.graph.digest-tools/handle-core-kg-proxy stub-core-kg-handler
                  ;; Semantic subgraph extraction target
                  hive-knowledge.graph.digest-tools/handle-subgraph-semantic
                  (fn [params]
                    (capture! :handle-subgraph-semantic params)
                    {:type "text" :text "{\"semantic\":true}"})]
      (f))))

;; =============================================================================
;; Routing Tests
;; =============================================================================

(deftest subgraph-defaults-to-semantic
  (testing "subgraph command without raw routes to semantic handler"
    (binding [*captured-calls* (atom [])]
      (with-redefs [hive-knowledge.graph.digest-tools/handle-core-kg-proxy stub-core-kg-handler
                    hive-knowledge.graph.digest-tools/handle-subgraph-semantic
                    (fn [params]
                      (capture! :handle-subgraph-semantic params)
                      {:type "text" :text "{\"semantic\":true}"})]
        (let [result (dt/handle-kg {:command "subgraph"
                                    :sg_query "test query"
                                    :scope "test-scope"})]
          ;; Should call semantic handler, NOT proxy
          (is (= 1 (count (filter #(= :handle-subgraph-semantic (first %))
                                  @*captured-calls*)))
              "semantic handler should be called once")
          (is (= 0 (count (filter #(= :proxy-to-core (first %))
                                  @*captured-calls*)))
              "core proxy should NOT be called")
          (is (= "{\"semantic\":true}" (:text result))))))))

(deftest subgraph-raw-proxies-to-core
  (testing "subgraph command with raw=true dispatches to the core handle-kg-subgraph primitive"
    (binding [*captured-calls* (atom [])]
      (with-redefs [hive-knowledge.graph.digest-tools/handle-core-kg-proxy stub-core-kg-handler
                    hive-knowledge.graph.digest-tools/handle-subgraph-semantic
                    (fn [params]
                      (capture! :handle-subgraph-semantic params)
                      {:type "text" :text "{\"semantic\":true}"})]
        (let [result  (dt/handle-kg {:command "subgraph"
                                     :sg_query "test query"
                                     :raw true})
              proxied (filter #(= :proxy-to-core (first %)) @*captured-calls*)]
          ;; Should call proxy, NOT semantic handler
          (is (= 1 (count proxied))
              "core proxy should be called once")
          (is (= "handle-kg-subgraph" (::handler (second (first proxied))))
              "raw subgraph goes straight to hive-mcp.tools.kg/handle-kg-subgraph")
          (is (= 0 (count (filter #(= :handle-subgraph-semantic (first %))
                                  @*captured-calls*)))
              "semantic handler should NOT be called")
          (is (= "{\"proxied\":true}" (:text result))))))))

(deftest subgraph-raw-string-coercion
  (testing "raw param coerced from string 'true' to boolean true"
    (binding [*captured-calls* (atom [])]
      (with-redefs [hive-knowledge.graph.digest-tools/handle-core-kg-proxy stub-core-kg-handler
                    hive-knowledge.graph.digest-tools/handle-subgraph-semantic
                    (fn [params]
                      (capture! :handle-subgraph-semantic params)
                      {:type "text" :text "{\"semantic\":true}"})]
        ;; MCP sends raw as string "true" — coercion should handle this
        (dt/handle-kg {"command" "subgraph"
                       "sg_query" "test query"
                       "raw" "true"})
        ;; After coercion, raw should be truthy → proxy path
        (is (pos? (count (filter #(= :proxy-to-core (first %))
                                 @*captured-calls*)))
            "string 'true' should coerce to boolean and route to proxy")))))

(deftest subgraph-raw-false-routes-semantic
  (testing "raw=false still routes to semantic handler"
    (binding [*captured-calls* (atom [])]
      (with-redefs [hive-knowledge.graph.digest-tools/handle-core-kg-proxy stub-core-kg-handler
                    hive-knowledge.graph.digest-tools/handle-subgraph-semantic
                    (fn [params]
                      (capture! :handle-subgraph-semantic params)
                      {:type "text" :text "{\"semantic\":true}"})]
        (dt/handle-kg {:command "subgraph"
                       :sg_query "test query"
                       :raw false})
        (is (= 1 (count (filter #(= :handle-subgraph-semantic (first %))
                                @*captured-calls*)))
            "raw=false should route to semantic handler")))))

(deftest subgraph-semantic-command-always-semantic
  (testing "subgraph-semantic is distinct from subgraph and always semantic"
    ;; The addon-handlers map captures handler fns at def time.
    ;; subgraph-semantic maps directly to the semantic handler (not handle-subgraph).
    ;; We verify structurally that the handler is the semantic one, not the router.
    (let [handlers       @#'dt/addon-handlers
          sg-handler     (get handlers "subgraph")
          sg-sem-handler (get handlers "subgraph-semantic")]
      ;; subgraph and subgraph-semantic should be different functions
      (is (not= sg-handler sg-sem-handler)
          "subgraph and subgraph-semantic should have different handlers")
      ;; subgraph-semantic should NOT be the router (handle-subgraph)
      ;; It should be the direct semantic handler
      (is (var? sg-sem-handler)
          "subgraph-semantic handler is a var, so a reload reaches it")))

  (testing "subgraph-semantic ignores raw param (calls extract-subgraph directly)"
    ;; When called via subgraph-semantic, it goes directly to the semantic
    ;; handler even if raw=true, because the handler map bypasses handle-subgraph.
    ;; We verify this by checking that the core proxy is NOT called.
    (binding [*captured-calls* (atom [])]
      (with-redefs [hive-knowledge.graph.digest-tools/handle-core-kg-proxy stub-core-kg-handler]
        ;; subgraph-semantic with raw=true — raw is irrelevant for this command
        (dt/handle-kg {:command "subgraph-semantic"
                       :sg_query "test query"
                       :raw true})
        (is (= 0 (count (filter #(= :proxy-to-core (first %))
                                @*captured-calls*)))
            "subgraph-semantic should never proxy to core, even with raw=true")))))

;; =============================================================================
;; Command Set Tests (structural — no IO needed)
;; =============================================================================

(deftest subgraph-in-addon-commands
  (testing "subgraph is in addon-commands, not core-commands"
    (let [addon-cmds @#'dt/addon-commands
          core-cmds  @#'dt/core-commands]
      (is (contains? addon-cmds "subgraph")
          "subgraph should be in addon-commands")
      (is (not (some #(= "subgraph" %) core-cmds))
          "subgraph should NOT be in core-commands"))))

(deftest subgraph-semantic-also-addon
  (testing "subgraph-semantic is also in addon-commands"
    (let [addon-cmds @#'dt/addon-commands]
      (is (contains? addon-cmds "subgraph-semantic")
          "subgraph-semantic should be in addon-commands"))))

(deftest raw-in-coerce-schema
  (testing "raw is in coerce-schema as boolean"
    (let [schema @#'dt/coerce-schema]
      (is (= [:boolean] (:raw schema))
          "raw should be coerced as boolean"))))

(deftest subgraph-handler-in-addon-handlers
  (testing "both subgraph and subgraph-semantic have handlers registered"
    (let [handlers @#'dt/addon-handlers]
      (is (ifn? (get handlers "subgraph"))
          "subgraph should have a handler")
      (is (ifn? (get handlers "subgraph-semantic"))
          "subgraph-semantic should have a handler"))))

(deftest addon-handlers-resolve-through-the-var
  ;; CBV plan 20261116185933-515fa836, step cbv-hive-knowledge-digest-tools.
  ;; alter-var-root, not with-redefs: the rebinding must reach code that
  ;; resolves the var LATER, which is what a reload does.
  (let [leaf     #'dt/handle-rank
        original @leaf
        frozen   original]
    (try
      (alter-var-root leaf (constantly (fn [_] ::rebound)))
      ;; Compared by identity, never called: a frozen entry would run the
      ;; real handler against a real store.
      (let [entry (get @#'dt/addon-handlers "rank")
            seen  (if (var? entry) @entry entry)]
        (is (= ::rebound (seen {}))
            "a rebound handler is seen through the dispatch table, no remount"))
      (is (not (identical? frozen @leaf))
          "control: a captured fn object is the OLD handler, the staleness #' removes")
      (finally (alter-var-root leaf (constantly original)))))
  (testing "census: no entry of addon-handlers is a captured defn object"
    ;; An entry is a var, or an anonymous #(...) closure that names its proxy
    ;; at call time (vcs-*, the core-kg and batch proxies). A captured defn
    ;; is the one shape that freezes: its class is the defn's own.
    (let [handlers @#'dt/addon-handlers
          defn-objs (set (keep (fn [[_ v]] (when (var? v) (class @v))) handlers))]
      (is (<= 30 (count (filter (comp var? val) handlers))) "non-vacuity: the named handlers are vars")
      (is (= [] (vec (sort (keep (fn [[k v]] (when (and (not (var? v)) (contains? defn-objs (class v))) k))
                                 handlers))))
          "these entries capture a defn object instead of its var"))))

(deftest raw-in-input-schema
  (testing "raw param is present in tool-def inputSchema"
    (let [properties (get-in dt/tool-def [:inputSchema :properties])]
      (is (contains? properties "raw")
          "raw should be in inputSchema properties")
      (is (= "boolean" (get-in properties ["raw" :type]))
          "raw should be typed as boolean"))))

(deftest relation-enum-mirrors-live-registry
  ;; R2 drift guard: the advertised `kg` relation enums must resolve from the
  ;; LIVE relation-type registry at advertisement time, not a value frozen at
  ;; namespace-load. Addon relations (:co-accessed, :projects-to) register
  ;; during initialize! — after this ns loads — so a static def would freeze at
  ;; the 7 core types. We prove dynamism by registering a probe relation AFTER
  ;; load and asserting it reaches the advertised enum; a frozen def fails this.
  (testing "advertised relation enums mirror (relation-types), not a frozen def"
    (let [relation-types (requiring-resolve 'hive-mcp.knowledge-graph.schema/relation-types)
          register!      (requiring-resolve 'hive-mcp.knowledge-graph.schema/register-relation-type!)
          ext-var        (requiring-resolve 'hive-mcp.knowledge-graph.schema/relation-type-extensions)
          props          (fn [] (get-in (first (dt/tool-defs)) [:inputSchema :properties]))
          probe          :r2-regression-probe]
      (try
        (register! probe)
        (let [live (set (map name (relation-types)))
              p    (props)]
          (is (contains? (set (get-in p ["relation" :enum])) "r2-regression-probe")
              "a relation registered AFTER ns-load must appear in the advertised `relation` enum")
          (is (= live (set (get-in p ["relation" :enum])))
              "`relation` enum must exactly mirror (relation-types)")
          (is (= live (set (get-in p ["relations" :items :enum])))
              "`relations` items enum must mirror (relation-types)")
          (is (= live (set (get-in p ["exclude_relations" :items :enum])))
              "`exclude_relations` items enum must mirror (relation-types)"))
        (finally
          (swap! @ext-var disj probe))))))

(deftest command-alias-and-fuzzy-suggestions
  ;; R3: `kg neighbour` (and other near-miss names) must resolve instead of
  ;; erroring, and genuine typos should get a 'did you mean' hint. Since
  ;; MKG-P2.4 nothing is proxied to core's consolidated handler: an unowned
  ;; command is answered locally with an explicit unknown-command error, and
  ;; the formerly proxy-only commands (cleanup-synthetics, remove-edge) are
  ;; addon commands that dispatch into hive-mcp.tools.kg.
  (testing "variant spellings alias to canonical addon commands"
    (is (= "neighbors" (get @#'dt/command-aliases "neighbour")))
    (is (= "neighbors" (get @#'dt/command-aliases "neighbours")))
    (is (= "neighborhood" (get @#'dt/command-aliases "neighbourhood")))
    (is (every? #(contains? @#'dt/addon-commands %) (vals @#'dt/command-aliases))
        "every alias target must be a real addon command so it routes locally"))
  (testing "nearest-commands finds close matches, ignores far ones"
    (is (= ["neighbors"] (#'dt/nearest-commands "nieghbors")))
    (is (some #{"neighbors"} (#'dt/nearest-commands "neighbour")))
    (is (empty? (#'dt/nearest-commands "zzzzzzzzzz"))))
  (testing "unrecognised command → explicit error with 'did you mean'"
    (binding [*captured-calls* (atom [])]
      (with-redefs [dt/handle-core-kg-proxy stub-core-kg-handler]
        (let [t (str (:text (dt/handle-kg {:command "nieghbors"})))]
          (is (str/includes? t "Unknown kg command 'nieghbors'"))
          (is (str/includes? t "Did you mean"))
          (is (str/includes? t "neighbors")))
        (is (empty? @*captured-calls*) "an unknown command never reaches core"))))
  (testing "unknown with no close match is still an explicit error, no hint"
    (let [t (str (:text (dt/handle-kg {:command "zzzzzzzzzz"})))]
      (is (str/includes? t "Unknown kg command 'zzzzzzzzzz'"))
      (is (not (str/includes? t "Did you mean")))
      (is (str/includes? t "help"))))
  (testing "cleanup-synthetics and remove-edge are promoted addon commands"
    (is (contains? @#'dt/addon-commands "cleanup-synthetics"))
    (is (contains? @#'dt/addon-commands "remove-edge"))
    (is (some #{"cleanup-synthetics"} @#'dt/all-commands))
    (binding [*captured-calls* (atom [])]
      (with-redefs [dt/handle-core-kg-proxy stub-core-kg-handler]
        (is (= "{\"proxied\":true}" (:text (dt/handle-kg {:command "cleanup-synthetics"}))))
        (is (= "{\"proxied\":true}" (:text (dt/handle-kg {:command "remove-edge"}))))
        (is (= ["handle-kg-cleanup-synthetics" "handle-kg-remove-edge"]
               (mapv (comp ::handler second) @*captured-calls*)))))))

;; =============================================================================
;; unknown-command-message — pure contract (MKG-P2.4)
;; =============================================================================

(def ^:private unknown-cases
  {:no-hint      ["zzz" []]
   :with-hint    ["nieghbors" ["neighbors"]]
   :two-hints    ["stat" ["stats" "path"]]
   :absent       [nil nil]})

(def ^:private gen-unknown-args
  (gen/tuple (gen/one-of [(gen/return nil) gen/string-alphanumeric])
             (gen/vector gen/string-alphanumeric 0 3)))

(defn- unknown-law
  "Always an explicit unknown-command string that points at help; the
   'Did you mean' hint appears exactly when hints exist (checked by the
   mutants below, which break one of the two halves)."
  [out]
  (and (string? out)
       (str/starts-with? out "Unknown kg command '")
       (str/includes? out "command=\"help\"")))

(deftrifecta unknown-command-message-contract
  hive-knowledge.graph.digest-tools/unknown-command-message
  {:golden-path "test/golden/graph/unknown-command-message.edn"
   :apply?      true
   :cases       unknown-cases
   :gen         gen-unknown-args
   :pred        unknown-law
   :num-tests   200
   :mutations   [["drops-help-pointer" (fn [raw near]
                                         (str "Unknown kg command '" raw "'."
                                              (when (seq near) (str " Did you mean: " (apply str near) "?"))))]
                 ["generic-error" (fn [_ _] "Unknown command")]]})

(deftest edge->node-view-includes-predicate
  ;; Hybrid relation model (item 5): the read-path projection surfaces the
  ;; free-text :predicate for open :relates edges, and omits it for structural
  ;; edges so it never adds noise.
  (testing "edge->node-view exposes :predicate only when present"
    (let [with-pred {:kg-edge/from "a" :kg-edge/to "b" :kg-edge/confidence 0.9
                     :kg-edge/scope "s" :kg-edge/predicate "causes"}
          without   {:kg-edge/from "a" :kg-edge/to "b" :kg-edge/confidence 0.9
                     :kg-edge/scope "s"}
          v-with    (lookup/edge->node-view with-pred "a")
          v-without (lookup/edge->node-view without "a")]
      (is (= "b" (:node-id v-with)) "neighbor id is relative to the current node")
      (is (= "causes" (:predicate v-with)) "predicate surfaced when present")
      (is (not (contains? v-without :predicate))
          "predicate key omitted for structural edges (no noise)"))))

(deftest subgraph-in-all-commands
  (testing "subgraph appears in all-commands list"
    (let [all-cmds @#'dt/all-commands]
      (is (some #(= "subgraph" %) all-cmds)
          "subgraph should be in all-commands")
      (is (some #(= "subgraph-semantic" %) all-cmds)
          "subgraph-semantic should be in all-commands"))))

(deftest datalog-graceful-without-provider
  ;; CARTO-DEVINCULATE P1 seam: the KG-supertool `datalog` command no longer
  ;; statically requires cartography.handlers.datalog. It resolves its provider
  ;; from the :carto/datalog extension at dispatch time. With no provider
  ;; registered (carto addon absent), it must degrade gracefully — never throw.
  (testing "datalog with no :carto/datalog provider returns graceful unavailable error"
    (let [dereg! (requiring-resolve 'hive-mcp.extensions.registry/deregister!)]
      (dereg! :carto/datalog) ;; ensure provider absent
      (let [result (dt/handle-kg {:command "datalog"
                                  :datalog "[:find ?e :where [?e :form/qn ?qn]]"})]
        (is (re-find #"carto datalog unavailable" (str (:text result)))
            "absent provider degrades to 'carto datalog unavailable'")
        (is (not (nil? result)) "graceful result, never a thrown exception")))))

(deftest datalog-delegates-to-registered-provider
  ;; The inverted seam: when a provider is registered under :carto/datalog,
  ;; the `datalog` command delegates to it and returns its result verbatim.
  (testing "datalog delegates to the registered :carto/datalog provider"
    (let [reg!   (requiring-resolve 'hive-mcp.extensions.registry/register!)
          dereg! (requiring-resolve 'hive-mcp.extensions.registry/deregister!)
          calls  (atom [])
          stub   (fn [params]
                   (swap! calls conj params)
                   {:type "text" :text "{\"datalog-provider\":true}"})]
      (try
        (reg! :carto/datalog stub)
        (let [result (dt/handle-kg {:command "datalog"
                                    :datalog "[:find ?e :where [?e :form/qn ?qn]]"})]
          (is (= 1 (count @calls)) "registered provider invoked exactly once")
          (is (= "{\"datalog-provider\":true}" (:text result))
              "provider result flows back through handle-kg"))
        (finally
          (dereg! :carto/datalog))))))