;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.lsp-inference.graph
  "Pure computation functions for LSP static-analysis inferences.

   All functions are pure — no IO, no requiring-resolve. Inputs are
   the vectors from lsp-mcp.analysis extractors:

     var-defs:   [{:ns sym :name sym :file str :row int :col int
                   :arglists [str] :private? bool :macro? bool :defined-by sym}]
     call-graph: [{:caller-ns sym :caller-fn sym :callee-ns sym :callee-fn sym
                   :file str :row int}]
     ns-graph:   [{:ns sym :depends-on #{sym} :dependents #{sym} :internal? bool}]

   Sprint 1: Protocol graph, fan-in/fan-out
   Sprint 2: Tarjan SCC, namespace cycles, dead code
   Sprint 3: Purity classification, architecture layering
   Sprint 4: Codebase mapping, keyword topology"
  (:require [clojure.string]
            [malli.core :as m]))

;; =============================================================================
;; Sprint 1: Protocol Implementation Graph
;; =============================================================================

(defn- protocol-def?
  "True if var-def was defined via defprotocol."
  [var-def]
  (some-> (:defined-by var-def) str (.contains "defprotocol")))

(defn- record-def?
  "True if var-def was defined via defrecord."
  [var-def]
  (some-> (:defined-by var-def) str (.contains "defrecord")))

(defn- type-def?
  "True if var-def was defined via deftype."
  [var-def]
  (some-> (:defined-by var-def) str (.contains "deftype")))

(defn- reify-def?
  "True if var-def was defined via reify."
  [var-def]
  (some-> (:defined-by var-def) str (.contains "reify")))

(defn- impl-kind
  "Classify the implementation kind of a var-def.
   Returns :defrecord, :deftype, :reify, or nil."
  [var-def]
  (cond
    (record-def? var-def) :defrecord
    (type-def? var-def)   :deftype
    (reify-def? var-def)  :reify
    :else                 nil))

(defn extract-protocol-impls
  "Extract protocol implementations from var-defs.

   clojure-lsp's :defined-by field marks defrecord/deftype/reify definitions.
   Cross-references with defprotocol definitions to find implementations.

   Input:  var-defs vector from lsp-mcp.analysis/extract-var-definitions
   Output: [{:protocol-ns sym :protocol-name sym
             :impl-ns sym :impl-name sym :impl-kind kw}]

   A pair is emitted ONLY when the impl var-def carries explicit evidence:
   a :protocols collection of qualified protocol symbols (e.g. 'my.protos/Greetable)
   that each name a defprotocol present in VAR-DEFS. clojure-lsp's var-defs
   carry no protocol association at all (:protocol-ns measured on 0 of 9615
   var-defs), so plain lsp input yields [] here. The earlier body paired every
   record with every protocol outside its own namespace, a cross join that
   fabricated 117012 :implements edges in carto's index. An empty result is the honest answer when the
   pairing data is absent; use hive-carto.cartography.scan.proto-source for
   pairings read out of the defrecord grammar."
  [var-defs]
  (let [;; Build protocol index: {name-str -> #{ns-str}}
        protocol-names (->> var-defs
                            (filter protocol-def?)
                            (reduce (fn [idx vd]
                                      (update idx (str (:name vd))
                                              (fnil conj #{}) (str (:ns vd))))
                                    {}))
        ;; Implementations: records/types/reify, identified by :defined-by
        impls (filter impl-kind var-defs)]
    (->> impls
         (mapcat (fn [vd]
                   (let [vd-ns   (str (:ns vd))
                         vd-name (str (:name vd))
                         kind    (impl-kind vd)]
                     ;; Only protocols the impl itself declares under :protocols are
                     ;; considered, and only when that protocol is defined in var-defs.
                     (for [proto-qn (:protocols vd)
                           :let [proto-sym  (symbol (str proto-qn))
                                 proto-ns   (namespace proto-sym)
                                 proto-name (name proto-sym)]
                           :when (and proto-ns
                                      (contains? (get protocol-names proto-name) proto-ns))]
                       {:protocol-ns   (symbol proto-ns)
                        :protocol-name (symbol proto-name)
                        :impl-ns       (symbol vd-ns)
                        :impl-name     (symbol vd-name)
                        :impl-kind     kind}))))
         ;; Deduplicate by [protocol-ns impl-ns impl-name]
         (distinct)
         vec)))

(defn protocol-implementation-graph
  "Build a protocol implementation graph from var-defs.

   Input:  var-defs vector from lsp-mcp.analysis/extract-var-definitions
   Output: {:protocols [{:ns sym :name sym}]
            :impls     [{:ns sym :name sym :kind kw}]
            :edges     [{:from-key str :to-key str :relation :implements
                         :confidence 1.0 :source-type :automated
                         :created-by \"hive-knowledge\"}]}"
  [var-defs]
  (let [protocols (->> var-defs
                       (filter protocol-def?)
                       (mapv (fn [vd] {:ns (:ns vd) :name (:name vd)})))
        impls     (extract-protocol-impls var-defs)
        edges     (->> impls
                       (mapv (fn [{:keys [impl-ns impl-name protocol-ns protocol-name]}]
                               {:from-key    (str "ns:" impl-ns "/" impl-name)
                                :to-key      (str "ns:" protocol-ns "/" protocol-name)
                                :relation    :implements
                                :confidence  1.0
                                :source-type :automated
                                :created-by  "hive-knowledge"})))]
    {:protocols protocols
     :impls     impls
     :edges     edges}))

(m/=> protocol-implementation-graph
      [:=> [:cat [:sequential [:map [:ns simple-symbol?] [:name simple-symbol?]]]]
       [:map
        [:protocols [:vector [:map [:ns simple-symbol?] [:name simple-symbol?]]]]
        [:impls [:vector [:map
                          [:protocol-ns simple-symbol?] [:protocol-name simple-symbol?]
                          [:impl-ns simple-symbol?] [:impl-name simple-symbol?]
                          [:impl-kind [:enum :defrecord :deftype :reify]]]]]
        [:edges [:vector [:map
                          [:from-key :string] [:to-key :string]
                          [:relation [:= :implements]]
                          [:confidence number?]
                          [:source-type [:= :automated]]
                          [:created-by :string]]]]]])

;; =============================================================================
;; Sprint 1: Fan-in/Fan-out Metrics
;; =============================================================================

(defn compute-fan-metrics
  "Compute fan-in (callers) and fan-out (callees) per function key.

   Input:  call-graph vector from lsp-mcp.analysis/extract-call-graph
   Output: {\"ns:my.ns/foo\" {:fan-in N :fan-out N}}"
  [call-graph]
  (reduce
   (fn [acc {:keys [caller-ns caller-fn callee-ns callee-fn]}]
     (let [caller-key (str "ns:" caller-ns "/" caller-fn)
           callee-key (str "ns:" callee-ns "/" callee-fn)]
       (-> acc
           (update-in [caller-key :fan-out] (fnil inc 0))
           (update-in [callee-key :fan-in] (fnil inc 0))
           ;; Ensure both keys have both metrics initialized
           (update-in [caller-key :fan-in] (fnil identity 0))
           (update-in [callee-key :fan-out] (fnil identity 0)))))
   {}
   call-graph))

(defn classify-fan-metrics
  "Classify functions by fan-in/fan-out thresholds.

   Input:  fan-metrics map from compute-fan-metrics
           opts map with optional :hub-threshold (default 5),
                :complex-threshold (default 8)
   Output: {:hotspots [{:key str :fan-in N :fan-out N}]   ;; both thresholds exceeded
            :hubs     [{:key str :fan-in N :fan-out N}]   ;; fan-in > threshold
            :complex  [{:key str :fan-in N :fan-out N}]}  ;; fan-out > threshold"
  [fan-metrics & {:keys [hub-threshold complex-threshold]
                  :or   {hub-threshold 5 complex-threshold 8}}]
  (reduce-kv
   (fn [acc k {:keys [fan-in fan-out]}]
     (let [entry {:key k :fan-in fan-in :fan-out fan-out}
           hub?  (> fan-in hub-threshold)
           cpx?  (> fan-out complex-threshold)]
       (cond
         (and hub? cpx?) (update acc :hotspots conj entry)
         hub?            (update acc :hubs conj entry)
         cpx?            (update acc :complex conj entry)
         :else           acc)))
   {:hotspots [] :hubs [] :complex []}
   fan-metrics))

;; =============================================================================
;; Sprint 2: Tarjan's SCC Algorithm
;; =============================================================================

(defn tarjan-scc
  "Tarjan's strongly connected components algorithm. O(V+E).

   Input:  adjacency-map {node -> #{neighbor}}
   Output: [#{scc-nodes}] — vector of sets, each set is one SCC.
           SCCs with |S| > 1 indicate cycles."
  [adjacency-map]
  (let [state (volatile! {:index   0
                          :stack   []
                          :on-stack #{}
                          :indices {}
                          :lowlinks {}
                          :sccs    []})]
    (letfn [(strongconnect [v]
              (let [{:keys [index]} @state]
                (vswap! state assoc-in [:indices v] index)
                (vswap! state assoc-in [:lowlinks v] index)
                (vswap! state update :index inc)
                (vswap! state update :stack conj v)
                (vswap! state update :on-stack conj v)
                ;; Visit successors
                (doseq [w (get adjacency-map v #{})]
                  (cond
                    (not (contains? (:indices @state) w))
                    (do (strongconnect w)
                        (vswap! state assoc-in [:lowlinks v]
                                (min (get-in @state [:lowlinks v])
                                     (get-in @state [:lowlinks w]))))

                    (contains? (:on-stack @state) w)
                    (vswap! state assoc-in [:lowlinks v]
                            (min (get-in @state [:lowlinks v])
                                 (get-in @state [:indices w])))))
                ;; If v is a root node, pop the SCC
                (when (= (get-in @state [:lowlinks v])
                         (get-in @state [:indices v]))
                  (let [stack (:stack @state)
                        idx   (.indexOf ^java.util.List (vec stack) v)
                        scc   (set (subvec (vec stack) idx))
                        remaining (subvec (vec stack) 0 idx)]
                    (vswap! state assoc :stack (vec remaining))
                    (vswap! state update :on-stack #(reduce disj % scc))
                    (vswap! state update :sccs conj scc)))))]
      ;; Visit all nodes
      (doseq [v (keys adjacency-map)]
        (when-not (contains? (:indices @state) v)
          (strongconnect v)))
      (:sccs @state))))

(defn detect-namespace-cycles
  "Detect cyclic namespace dependencies using Tarjan's SCC.

   Input:  ns-graph vector from lsp-mcp.analysis/extract-namespace-graph
   Output: {:cycles     [#{ns-sym}]  — sets with |S| > 1
            :cycle-edges [{:from ns-sym :to ns-sym}] — edges within cycles}"
  [ns-graph]
  (let [;; Build adjacency map from ns-graph
        adj-map (reduce
                 (fn [acc {:keys [ns depends-on]}]
                   (assoc acc ns (or depends-on #{})))
                 {}
                 ns-graph)
        ;; Run Tarjan
        all-sccs (tarjan-scc adj-map)
        ;; Filter to cycles only (|S| > 1)
        cycles   (filterv #(> (count %) 1) all-sccs)
        ;; Extract edges within cycles
        cycle-nodes (reduce into #{} cycles)
        cycle-edges (->> ns-graph
                         (filter #(contains? cycle-nodes (:ns %)))
                         (mapcat (fn [{:keys [ns depends-on]}]
                                   (for [dep (or depends-on #{})
                                         :when (contains? cycle-nodes dep)]
                                     {:from ns :to dep})))
                         vec)]
    {:cycles      cycles
     :cycle-edges cycle-edges}))

;; =============================================================================
;; Sprint 2: Dead Code Detection
;; =============================================================================

(def ^:private entry-point-patterns
  "Regex patterns for functions that are entry points (should not be flagged as dead)."
  [#"-main$"
   #"^init[!]?$"
   #"^start[!]?$"
   #"^stop[!]?$"
   #"^halt[!]?$"
   #"^reset[!]?$"
   #"^mount[!]?$"
   #"^unmount[!]?$"
   #"^handler$"
   #"^routes$"
   #"^app$"
   #"^system$"
   #"^config$"])

(defn detect-dead-code
  "Detect public vars with zero fan-in (never called).

   Excludes:
   - Private vars
   - Entry-point patterns (-main, init!, start!, etc.)
   - Macros (used at compile time, may not appear in call-graph)
   - Protocol definitions (used via implementation)
   - Custom exclusion patterns via opts

   Input:  var-defs vector, call-graph vector
           opts: {:exclude-patterns [regex], :exclude-ns #{sym}}
   Output: {:dead-vars  [{:ns sym :name sym :file str :row int}]
            :dead-count N}"
  [var-defs call-graph & {:keys [exclude-patterns exclude-ns]
                          :or   {exclude-patterns [] exclude-ns #{}}}]
  (let [fan-metrics  (compute-fan-metrics call-graph)
        all-patterns (into entry-point-patterns exclude-patterns)
        dead-vars    (->> var-defs
                          (remove :private?)
                          (remove :macro?)
                          (remove protocol-def?)
                          (remove #(contains? exclude-ns (:ns %)))
                          (remove #(some (fn [p] (re-find p (str (:name %)))) all-patterns))
                          (filter (fn [vd]
                                    (let [k (str "ns:" (:ns vd) "/" (:name vd))]
                                      (zero? (get-in fan-metrics [k :fan-in] 0)))))
                          (mapv (fn [vd]
                                  {:ns   (:ns vd)
                                   :name (:name vd)
                                   :file (:file vd)
                                   :row  (:row vd)})))]
    {:dead-vars  dead-vars
     :dead-count (count dead-vars)}))

;; =============================================================================
;; Sprint 3: Purity Classification
;; =============================================================================

(def ^:private known-impure-sinks
  "Set of known impure function names (side-effecting)."
  #{"swap!" "reset!" "vswap!" "vreset!"
    "alter!" "commute" "ref-set"
    "spit" "println" "prn" "print" "printf"
    "send" "send-off" "send-via"
    "deliver" "put!" "take!" ">!" ">!!" "<!" "<!!"
    "atom" "agent" "ref"
    "future" "pmap"
    "alter-var-root"
    "set!"
    ;; IO
    "slurp" "flush"
    ;; Java interop markers
    ".write" ".read" ".close" ".flush" ".delete" ".mkdir" ".mkdirs"})

(defn- java-interop-call?
  "True if the callee looks like Java interop (starts with . or contains /)."
  [{:keys [callee-fn]}]
  (let [s (str callee-fn)]
    (or (.startsWith s ".")
        (.contains s "/"))))

(defn classify-purity
  "Classify function purity via transitive closure over call-graph.

   A function is impure if it:
   1. Directly calls a known impure sink
   2. Calls a function classified as impure (transitive)
   3. Uses Java interop (heuristic — conservative)

   Input:  call-graph vector, var-defs vector
           opts: {:extra-sinks #{str}}
   Output: {\"ns:my.ns/foo\" {:purity :pure|:impure|:unknown :reason str}}"
  [call-graph _var-defs & {:keys [extra-sinks] :or {extra-sinks #{}}}]
  (let [all-sinks (into known-impure-sinks extra-sinks)
        ;; Build caller->callees adjacency
        caller->callees (reduce
                         (fn [acc {:keys [caller-ns caller-fn callee-ns callee-fn]
                                   :as edge}]
                           (let [ck (str "ns:" caller-ns "/" caller-fn)
                                 callee-name (str callee-fn)]
                             (update acc ck (fnil conj [])
                                     {:key   (str "ns:" callee-ns "/" callee-fn)
                                      :name  callee-name
                                      :interop? (java-interop-call? edge)})))
                         {}
                         call-graph)
        ;; All function keys
        all-keys (into (set (keys caller->callees))
                       (mapcat (fn [callees] (map :key callees))
                               (vals caller->callees)))
        ;; Phase 1: Direct impurity
        direct-impure (reduce
                       (fn [acc [caller callees]]
                         (if-let [reason (some (fn [{:keys [name interop?]}]
                                                 (cond
                                                   (contains? all-sinks name)
                                                   (str "calls impure sink: " name)
                                                   interop?
                                                   (str "java interop: " name)))
                                               callees)]
                           (assoc acc caller {:purity :impure :reason reason})
                           acc))
                       {}
                       caller->callees)
        ;; Phase 2: Transitive closure (BFS)
        result (loop [classified direct-impure
                      worklist   (vec (keys direct-impure))
                      visited    (set (keys direct-impure))]
                 (if (empty? worklist)
                   classified
                   (let [;; Find callers of impure functions
                         new-impure (reduce
                                     (fn [acc [caller callees]]
                                       (if (contains? classified caller)
                                         acc
                                         (if-let [impure-callee
                                                  (some (fn [{:keys [key]}]
                                                          (when (contains? classified key)
                                                            key))
                                                        callees)]
                                           (assoc acc caller
                                                  {:purity :impure
                                                   :reason (str "transitively impure via " impure-callee)})
                                           acc)))
                                     {}
                                     caller->callees)
                         new-keys (keys new-impure)]
                     (recur (merge classified new-impure)
                            (vec (remove visited new-keys))
                            (into visited new-keys)))))]
    ;; Fill in pure classification for remaining keys
    (reduce
     (fn [acc k]
       (if (contains? acc k)
         acc
         (assoc acc k {:purity :pure :reason "no impure callees detected"})))
     result
     all-keys)))

;; =============================================================================
;; Sprint 3: Architecture Layering Validation
;; =============================================================================

(defn validate-layering
  "Validate namespace dependencies against layering rules.

   Rules format: [{:name str :higher regex :lower regex}]
   A violation occurs when a namespace matching :lower depends on
   a namespace matching :higher.

   Example rule:
     {:name \"domain-infra\" :higher #\".*\\.domain\\..*\" :lower #\".*\\.infra\\..*\"}
   Means: infra should not depend on domain.

   Input:  ns-graph vector, rules vector
   Output: {:violations  [{:rule str :from ns-sym :to ns-sym}]
            :conformant? bool}"
  [ns-graph rules]
  (let [violations
        (->> ns-graph
             (mapcat (fn [{:keys [ns depends-on]}]
                       (for [dep (or depends-on #{})
                             {:keys [name higher lower]} rules
                             :let [ns-str (str ns)
                                   dep-str (str dep)]
                             :when (and (re-matches lower ns-str)
                                        (re-matches higher dep-str))]
                         {:rule name :from ns :to dep})))
             vec)]
    {:violations  violations
     :conformant? (empty? violations)}))

;; =============================================================================
;; Sprint 4: Codebase Mapping
;; =============================================================================

(defn- file-uri->path
  "Strip file:// prefix and normalize path."
  [uri]
  (if (and (string? uri) (.startsWith ^String uri "file://"))
    (subs uri 7)
    (str uri)))

(defn- path-segments
  "Split a file path into directory segments (excluding filename)."
  [path]
  (let [parts (clojure.string/split path #"/")]
    (butlast parts)))

(defn- path-module
  "Extract a module identifier from a file path.
   e.g. 'src/hive_mcp/tools/memory/scope.clj' -> 'tools/memory'"
  [path prefix-depth]
  (let [parts (clojure.string/split path #"/")
        ;; Skip prefix-depth segments (e.g. 'src/hive_mcp/' = 2)
        relevant (drop prefix-depth (butlast parts))]
    (if (seq relevant)
      (clojure.string/join "/" relevant)
      "(root)")))

(defn codebase-map
  "Build a structural map of the codebase from var-defs.

   Groups functions by file and directory module to show where code lives,
   its density, and composition (public/private, macros, protocols, etc.).

   Input:  var-defs vector, call-graph vector (optional, for fan metrics overlay)
           opts: {:prefix-depth N  — path segments to skip for module grouping (default 2)
                  :fan-metrics map  — pre-computed fan metrics to overlay}
   Output: {:modules {module-path {:files N :fns N :public N :private N
                                    :protocols N :macros N :max-row N
                                    :namespaces #{sym}}}
            :files   {file-path {:ns sym :fns N :public N :private N
                                  :protocols N :macros N :max-row N}}
            :summary {:total-files N :total-fns N :total-modules N
                      :largest-module {:name str :fns N}
                      :largest-file {:path str :fns N}
                      :deepest-nesting N}}"
  [var-defs & {:keys [prefix-depth]
               :or   {prefix-depth 2}}]
  (let [;; Per-file stats
        by-file (group-by (comp file-uri->path :file) var-defs)
        file-stats
        (reduce-kv
         (fn [acc path vds]
           (assoc acc path
                  {:ns         (-> vds first :ns)
                   :fns        (count vds)
                   :public     (count (remove :private? vds))
                   :private    (count (filter :private? vds))
                   :protocols  (count (filter protocol-def? vds))
                   :macros     (count (filter :macro? vds))
                   :max-row    (reduce max 0 (map :row vds))
                   :defined-by (frequencies (map #(some-> (:defined-by %) name) vds))}))
         {}
         by-file)

        ;; Per-module stats (directory grouping)
        module-groups (group-by #(path-module (key %) prefix-depth) file-stats)
        module-stats
        (reduce-kv
         (fn [acc mod-name file-entries]
           (let [all-vds (mapcat (fn [[path _]] (get by-file path)) file-entries)]
             (assoc acc mod-name
                    {:files      (count file-entries)
                     :fns        (count all-vds)
                     :public     (count (remove :private? all-vds))
                     :private    (count (filter :private? all-vds))
                     :protocols  (count (filter protocol-def? all-vds))
                     :macros     (count (filter :macro? all-vds))
                     :max-row    (reduce max 0 (map :row all-vds))
                     :namespaces (set (map :ns all-vds))})))
         {}
         module-groups)

        ;; Summary
        largest-mod (when (seq module-stats)
                      (apply max-key #(:fns (val %)) module-stats))
        largest-file (when (seq file-stats)
                       (apply max-key #(:fns (val %)) file-stats))
        deepest (if (seq file-stats)
                  (reduce max 0 (map #(count (path-segments (key %))) file-stats))
                  0)]

    {:modules module-stats
     :files   file-stats
     :summary {:total-files   (count file-stats)
               :total-fns     (count var-defs)
               :total-modules (count module-stats)
               :largest-module (when largest-mod
                                 {:name (key largest-mod) :fns (:fns (val largest-mod))})
               :largest-file   (when largest-file
                                 {:path (key largest-file) :fns (:fns (val largest-file))})
               :deepest-nesting deepest}}))

(defn overlay-metrics
  "Overlay fan-metrics and purity data onto a codebase-map.

   Enriches each module/file with aggregated hotspot counts,
   impure function counts, and dead code counts.

   Input:  codebase-map result, var-defs, fan-metrics classified,
           purity-map, dead-code result
   Output: codebase-map with :hotspots, :impure-fns, :dead-fns added per module"
  [cbase var-defs {:keys [hotspots hubs complex]} purity-map dead-data]
  (let [;; Build lookup: fn-key -> ns -> file
        key->file (reduce (fn [acc vd]
                            (assoc acc (str "ns:" (:ns vd) "/" (:name vd))
                                   (file-uri->path (:file vd))))
                          {} var-defs)
        ;; Count hotspots per file
        hotspot-by-file (frequencies (keep #(get key->file (:key %)) hotspots))
        hub-by-file     (frequencies (keep #(get key->file (:key %)) hubs))
        complex-by-file (frequencies (keep #(get key->file (:key %)) complex))
        ;; Count impure per file
        impure-by-file (frequencies
                        (keep (fn [[k v]]
                                (when (= :impure (:purity v))
                                  (get key->file k)))
                              purity-map))
        ;; Count dead per file
        dead-by-file (frequencies
                      (map #(file-uri->path (:file %))
                           (:dead-vars dead-data)))
        ;; Enrich files
        enriched-files
        (reduce-kv
         (fn [acc path stats]
           (assoc acc path
                  (merge stats
                         {:hotspots  (get hotspot-by-file path 0)
                          :hubs      (get hub-by-file path 0)
                          :complex   (get complex-by-file path 0)
                          :impure    (get impure-by-file path 0)
                          :dead      (get dead-by-file path 0)})))
         {}
         (:files cbase))]
    (assoc cbase :files enriched-files)))

;; =============================================================================
;; Contracts
;; =============================================================================

;; The three input shapes that lsp-mcp analysis extractors hand to this
;; namespace. Element maps are OPEN: lsp-mcp carries more keys than this layer
;; reads, and this layer reads only the ones named in each docstring.
(def ^:private VarDef
  [:map
   [:ns   simple-symbol?]
   [:name simple-symbol?]])

(def ^:private VarDefs [:sequential VarDef])

(def ^:private CallGraph [:sequential :map])

(def ^:private NsEntry
  [:map
   [:ns         simple-symbol?]
   [:depends-on {:optional true} [:maybe [:set simple-symbol?]]]])

(def ^:private NsGraph [:sequential NsEntry])

(def ^:private FanMetrics
  [:map-of :string [:map [:fan-in nat-int?] [:fan-out nat-int?]]])

(def ^:private FanEntry
  [:map [:key :string] [:fan-in nat-int?] [:fan-out nat-int?]])

(m/=> extract-protocol-impls
      [:=> [:cat VarDefs]
       [:vector [:map
                 [:protocol-ns   simple-symbol?]
                 [:protocol-name simple-symbol?]
                 [:impl-ns       simple-symbol?]
                 [:impl-name     simple-symbol?]
                 [:impl-kind     [:enum :defrecord :deftype :reify]]]]])

;; NOTE: input is :any on purpose — reduce over nil is (), over a map is
;; ([k v]) pairs; the property suite feeds maps through this path.
(m/=> compute-fan-metrics [:=> [:cat :any] FanMetrics])

(m/=> classify-fan-metrics
      [:function
       [:=> [:cat FanMetrics [:* :any]]
        [:map
         [:hotspots [:vector FanEntry]]
         [:hubs     [:vector FanEntry]]
         [:complex  [:vector FanEntry]]]]])

(m/=> tarjan-scc
      [:=> [:cat [:map-of :any [:set :any]]]
       [:vector [:set :any]]])

(m/=> detect-namespace-cycles
      [:=> [:cat NsGraph]
       [:map
        [:cycles      [:vector [:set simple-symbol?]]]
        [:cycle-edges [:vector [:map [:from simple-symbol?] [:to simple-symbol?]]]]]])

(m/=> detect-dead-code
      [:function
       [:=> [:cat VarDefs CallGraph [:* :any]]
        [:map
         [:dead-vars  [:vector :map]]
         [:dead-count nat-int?]]]])

(m/=> classify-purity
      [:function
       [:=> [:cat CallGraph :any [:* :any]]
        [:map-of :string
         [:map [:purity [:enum :pure :impure :unknown]] [:reason :string]]]]])

(m/=> validate-layering
      [:=> [:cat NsGraph [:sequential :map]]
       [:map
        [:violations  [:vector :map]]
        [:conformant? :boolean]]])

(m/=> codebase-map
      [:function
       [:=> [:cat VarDefs [:* :any]]
        [:map
         [:modules [:map-of :string :map]]
         [:files   [:map-of :string :map]]
         [:summary :map]]]])

(m/=> overlay-metrics
      [:=> [:cat :map VarDefs
            [:map
             [:hotspots {:optional true} [:sequential :map]]
             [:hubs     {:optional true} [:sequential :map]]
             [:complex  {:optional true} [:sequential :map]]]
            :any :any]
       :map])
