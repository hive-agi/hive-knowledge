;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.digest
  "KG Digestion — transforms raw KG traversal data into ranked,
   clustered, and synthesized knowledge artifacts.

   Extension points for KG digest operations.
   Registry keys: :kd/rank (rank-nodes), :kd/cluster (cluster-themes),
                  :kd/bridges (find-bridges), :kd/synthesize (synthesize-digest),
                  :kd/diff (snapshot-diff), :kd/digest (full-digest)

   Algorithms:
   - rank-nodes: PageRank-inspired scoring with temporal decay
   - cluster-themes: Label propagation community detection
   - find-bridges: Cross-cluster bridge node identification
   - synthesize-digest: Structured narrative from ranked/clustered data
   - snapshot-diff: Incremental diff between two KG states
   - full-digest: Orchestrator combining all of the above

   Uses hive-mcp.knowledge-graph.edges for KG access (same as similarity.clj)."
  (:require [hive-knowledge.host.kg :as edges]
            [hive-dsl.result :as r]
            [hive-knowledge.graph.activation :as activation]
            [hive-weave.safe :as weave]
            [clojure.string :as str]
            [clojure.set]
            [hive-knowledge.graph.edge-reader :as er]
            [malli.core :as m]))

(def ^:const access-counts-timeout-ms
  "Cap Milvus access-counts query so a hung vector store can't stall digest."
  2000)

;; =============================================================================
;; Configuration Constants
;; =============================================================================

(def ^:const default-digest-limit
  "Default max nodes in digest output."
  30)

;; Scoring weights (tunable)
(def ^:const weight-connectivity 0.30)
(def ^:const weight-recency      0.20)
(def ^:const weight-confidence    0.25)
(def ^:const weight-access-freq   0.25)

;; Temporal decay parameter (λ)
(def ^:const recency-lambda 0.05)

;; Label propagation max iterations
(def ^:const max-lp-iterations 20)

;; =============================================================================
;; KG Access Helpers (direct require, same as similarity.clj)
;; =============================================================================

(defn- fetch-edges
  "Fetch edges for `scope` through the bounded edge reader.
   scope: string -> that scope's edges (indexed);
          set/seq -> the union of each scope's edges (HCR fan-in);
          nil -> at most `er/default-unscoped-limit` edges, never the
                 whole graph."
  [scope]
  (er/scoped-or-capped (if (or (string? scope) (coll? scope)) scope nil)))

;; =============================================================================
;; Pure Helpers
;; =============================================================================

(defn to-epoch-ms
  "Coerce a date-like value to epoch milliseconds. Returns 0 for unrecognized types."
  [v]
  (cond
    (instance? java.util.Date v) (.getTime ^java.util.Date v)
    (number? v) (long v)
    :else 0))

(m/=> to-epoch-ms [:=> [:cat :any] :int])

(defn min-epoch-ms
  "Return the earliest of an existing epoch-ms and a new date-like value.
   If existing is nil, returns the new value's epoch-ms."
  [existing new-val]
  (let [ms (to-epoch-ms new-val)]
    (if existing (min existing ms) ms)))

(m/=> min-epoch-ms [:=> [:cat [:maybe :int] :any] :int])

(defn extract-access-count
  "Extract [id access-count] from a memory entry. Returns nil if id is missing."
  [entry]
  (when-let [id (:id entry)]
    [id (or (:access-count entry) (:recall-count entry) 0)]))

(m/=> extract-access-count [:=> [:cat :map] [:maybe [:tuple :string :int]]])

(defn edge-identity-key
  "Extract the identity key [from to relation] from a KG edge."
  [edge]
  (let [[from to] (activation/edge-endpoints edge)]
    [from to (activation/edge-relation edge)]))

(m/=> edge-identity-key [:=> [:cat :map] [:tuple :any :any :any]])

(defn extract-edge-confidence
  "Extract [identity-key confidence] from a KG edge."
  [edge]
  [(edge-identity-key edge) (activation/edge-confidence edge)])

(m/=> extract-edge-confidence [:=> [:cat :map] [:tuple [:tuple :any :any :any] :double]])

;; =============================================================================
;; Adjacency Building
;; =============================================================================

(defn- build-adjacency
  "Build adjacency data from a collection of edges.
   Returns {:nodes #{node-ids}
            :adj {node-id #{neighbor-ids}}
            :in-degree {node-id n}
            :out-degree {node-id n}
            :edge-confidences {node-id [confidences]}
            :node-tags {node-id #{tags}}
            :node-created {node-id instant-millis}}"
  [edges]
  (reduce
   (fn [acc edge]
     (let [[from to] (activation/edge-endpoints edge)
           conf (activation/edge-confidence edge)
           tags (or (:tags edge) (:kg-edge/tags edge))
           created (or (:created edge) (:kg-edge/created-at edge) (:kg-edge/created edge))]
       (-> acc
           (update :nodes conj from to)
           (update-in [:adj from] (fnil conj #{}) to)
           (update-in [:adj to] (fnil conj #{}) from)
           (update-in [:out-degree from] (fnil inc 0))
           (update-in [:in-degree to] (fnil inc 0))
           (update-in [:edge-confidences from] (fnil conj []) conf)
           (update-in [:edge-confidences to] (fnil conj []) conf)
           (cond-> (seq tags)
             (-> (update-in [:node-tags from] (fnil into #{}) tags)
                 (update-in [:node-tags to] (fnil into #{}) tags)))
           (cond-> created
             (-> (update-in [:node-created from] min-epoch-ms created)
                 (update-in [:node-created to] min-epoch-ms created))))))
   {:nodes #{} :adj {} :in-degree {} :out-degree {}
    :edge-confidences {} :node-tags {} :node-created {}}
   edges))

;; =============================================================================
;; Rank Nodes (:kd/rank)
;; =============================================================================

(defn- mean [coll]
  (if (empty? coll)
    0.0
    (/ (reduce + 0.0 coll) (count coll))))

(defn rank-nodes
  "Score nodes by connectivity + recency + confidence + access-frequency.

   score(node) = α·connectivity + β·recency + γ·confidence + δ·access-freq

   Input: {:keys [scope limit] :or {limit 30}}
   Output: [{:node-id :score :breakdown {:connectivity :recency :confidence :access-freq}} ...]

   Registry key: :kd/rank"
  [{:keys [scope limit]}]
  (let [limit-val (or limit default-digest-limit)
        edges (fetch-edges scope)]
    (if (empty? edges)
      []
      (let [{:keys [nodes in-degree out-degree edge-confidences
                    node-tags node-created]} (build-adjacency edges)
            max-degree (max 1 (apply max (concat (vals in-degree) (vals out-degree) [1])))
            now-millis (System/currentTimeMillis)
            day-millis (* 24 60 60 1000)
            ;; Access frequency from backend metadata (if available).
            ;; Routed through vectordb.facade so the :default slot (Chroma,
            ;; Milvus, Qdrant) is respected — previously pinned to Chroma.
            ;; Wrapped in hive-weave/safe-future: a hung Milvus call would
            ;; otherwise stall catchup indefinitely (try/catch can't unstick a hang).
            access-counts (let [res (weave/safe-future
                                     {:timeout-ms access-counts-timeout-ms
                                      :name       "rank-nodes/access-counts"}
                                     (when-let [query-fn (requiring-resolve 'hive-mcp.vectordb.facade/query-entries)]
                                       (let [entries (query-fn :limit 500 :include-expired? false)]
                                         (into {} (keep extract-access-count) entries))))]
                            (if (r/ok? res) (:ok res) nil))
            max-access (max 1 (if (seq access-counts)
                                (apply max (vals access-counts))
                                1))
            scored (for [node-id nodes]
                     (let [in-d  (get in-degree node-id 0)
                           out-d (get out-degree node-id 0)
                           connectivity (/ (+ in-d out-d) (double max-degree))

                           created-ms (get node-created node-id 0)
                           days-since (if (pos? created-ms)
                                        (/ (- now-millis created-ms) (double day-millis))
                                        30.0)
                           recency (Math/exp (- (* recency-lambda days-since)))

                           confs (get edge-confidences node-id [0.5])
                           confidence (mean confs)

                           acc-count (get access-counts node-id 0)
                           access-freq (if (pos? max-access)
                                         (/ (Math/log (+ 1.0 acc-count))
                                            (Math/log (+ 1.0 max-access)))
                                         0.0)

                           score (+ (* weight-connectivity connectivity)
                                    (* weight-recency recency)
                                    (* weight-confidence confidence)
                                    (* weight-access-freq access-freq))]
                       {:node-id node-id
                        :score (double score)
                        :breakdown {:connectivity (double connectivity)
                                    :recency (double recency)
                                    :confidence (double confidence)
                                    :access-freq (double access-freq)}
                        :tags (vec (get node-tags node-id #{}))
                        :degree (+ in-d out-d)}))]
        (->> scored
             (sort-by :score >)
             (take limit-val)
             vec)))))

(m/=> rank-nodes [:=> [:cat :map] [:vector [:map [:node-id :any] [:score :double] [:breakdown :map]]]])

;; =============================================================================
;; Cluster Themes (:kd/cluster)
;; =============================================================================

(defn- label-propagation
  "Simple label propagation for community detection.
   Each node starts with its own label, then iteratively adopts
   the most common label among its neighbors.
   Returns {node-id label}."
  [adj-map nodes max-iter]
  (let [node-vec (vec nodes)]
    (loop [labels (zipmap node-vec node-vec)
           iter 0]
      (if (>= iter max-iter)
        labels
        (let [new-labels
              (reduce
               (fn [acc node]
                 (let [neighbors (get adj-map node #{})
                       neighbor-labels (keep labels neighbors)]
                   (if (empty? neighbor-labels)
                     acc
                     (let [freq (frequencies neighbor-labels)
                           best-label (key (apply max-key val freq))]
                       (assoc acc node best-label)))))
               labels
               ;; Shuffle node order for stability
               (shuffle node-vec))]
          (if (= new-labels labels)
            labels ;; converged
            (recur new-labels (inc iter))))))))

(defn- name-cluster
  "Generate a theme name from the most frequent tags in a cluster."
  [node-ids node-tags]
  (let [all-tags (mapcat #(get node-tags % []) node-ids)
        freq (frequencies all-tags)
        top-tags (->> freq
                      (sort-by val >)
                      (take 3)
                      (map key))]
    (if (seq top-tags)
      (str/join " + " top-tags)
      (str "Cluster-" (hash (first node-ids))))))

(defn cluster-themes
  "Group nodes into thematic clusters using label propagation.

   Input: {:keys [scope limit]}
   Output: [{:theme \"FP Patterns\" :nodes [...] :coherence 0.87
             :tags [\"fp\" \"patterns\"] :node-count n}]

   Registry key: :kd/cluster"
  [{:keys [scope limit]}]
  (let [edges (fetch-edges scope)]
    (if (empty? edges)
      []
      (let [{:keys [nodes adj edge-confidences node-tags]} (build-adjacency edges)
            labels (label-propagation adj nodes max-lp-iterations)
            ;; Group by label
            groups (group-by val labels)
            ;; Build cluster descriptors
            clusters
            (for [[_label members] groups
                  :let [node-ids (mapv key members)
                        cluster-tags (mapcat #(get node-tags % []) node-ids)
                        tag-freq (frequencies cluster-tags)
                        top-tags (->> tag-freq (sort-by val >) (take 5) (map key) vec)
                        ;; Coherence = avg intra-cluster edge confidence
                        intra-edges (for [n node-ids
                                          c (get edge-confidences n [])
                                          :let [neighbors (get adj n #{})]
                                          :when (some (set node-ids) neighbors)]
                                      c)
                        coherence (if (seq intra-edges)
                                    (mean intra-edges)
                                    0.0)]
                  :when (> (count node-ids) 1)]
              {:theme (name-cluster node-ids node-tags)
               :nodes node-ids
               :node-count (count node-ids)
               :coherence (double coherence)
               :tags top-tags})]
        (->> clusters
             (sort-by :node-count >)
             (take (or limit 20))
             vec)))))

(m/=> cluster-themes [:=> [:cat :map] [:vector [:map [:theme :string] [:nodes [:vector :any]] [:node-count :int] [:coherence :double] [:tags [:vector :any]]]]])

;; =============================================================================
;; Find Bridges (:kd/bridges)
;; =============================================================================

(defn find-bridges
  "Identify bridge nodes connecting different clusters.

   Bridge score = distinct-clusters-connected × avg cross-cluster edge confidence.

   Input: {:keys [scope limit]}
   Output: [{:node-id :bridge-score :clusters-connected [...] :role \"bridge\"}]

   Registry key: :kd/bridges"
  [{:keys [scope limit]}]
  (let [edges (fetch-edges scope)]
    (if (empty? edges)
      []
      (let [{:keys [nodes adj edge-confidences node-tags]} (build-adjacency edges)
            labels (label-propagation adj nodes max-lp-iterations)
            ;; For each node, check how many distinct cluster labels its neighbors have
            bridges
            (for [node-id nodes
                  :let [node-label (get labels node-id)
                        neighbors (get adj node-id #{})
                        neighbor-labels (set (keep labels neighbors))
                        cross-cluster (disj neighbor-labels node-label)
                        n-cross (count cross-cluster)]
                  :when (pos? n-cross)
                  :let [confs (get edge-confidences node-id [0.5])
                        avg-conf (mean confs)
                        score (* n-cross avg-conf)]]
              {:node-id node-id
               :bridge-score (double score)
               :clusters-connected (vec (conj cross-cluster node-label))
               :cross-cluster-count n-cross
               :tags (vec (get node-tags node-id #{}))
               :role "bridge"})]
        (->> bridges
             (sort-by :bridge-score >)
             (take (or limit 10))
             vec)))))

(m/=> find-bridges [:=> [:cat :map] [:vector [:map [:node-id :any] [:bridge-score :double]]]])

;; =============================================================================
;; Synthesize Digest (:kd/synthesize)
;; =============================================================================

(defn synthesize-digest
  "Given ranked nodes, clusters, and bridges — produce a structured digest.

   Input: {:keys [top-nodes clusters bridges scope]}
   Output: {:title :generated-at :top-nodes :clusters :bridges :narrative}

   Registry key: :kd/synthesize"
  [{:keys [top-nodes clusters bridges scope]}]
  (let [scope-label (or scope "global")
        now (java.time.Instant/now)
        ;; Build narrative summary
        cluster-summaries
        (for [{:keys [theme node-count coherence]} (take 5 clusters)]
          (format "%s (%d nodes, %.2f coherence)" theme node-count coherence))

        bridge-summaries
        (for [{:keys [node-id cross-cluster-count]} (take 3 bridges)]
          (format "%s (connects %d clusters)" node-id cross-cluster-count))

        narrative
        (str/join "\n"
                  (cond-> [(format "KG Digest for scope '%s' — %d top nodes, %d clusters, %d bridges."
                                   scope-label (count top-nodes) (count clusters) (count bridges))]
                    (seq cluster-summaries)
                    (conj (str "\nTop clusters: " (str/join "; " cluster-summaries)))
                    (seq bridge-summaries)
                    (conj (str "\nKey bridges: " (str/join "; " bridge-summaries)))))]
    {:title (str "KG Digest: " scope-label)
     :generated-at (str now)
     :top-nodes (mapv #(select-keys % [:node-id :score :tags :degree]) (take 10 top-nodes))
     :clusters (mapv #(select-keys % [:theme :coherence :node-count :tags]) (take 10 clusters))
     :bridges (mapv #(select-keys % [:node-id :bridge-score :clusters-connected :role]) (take 5 bridges))
     :narrative narrative
     :stats {:total-nodes (count top-nodes)
             :total-clusters (count clusters)
             :total-bridges (count bridges)}}))

(m/=> synthesize-digest [:=> [:cat :map] [:map [:title :string] [:generated-at :string] [:top-nodes [:vector :map]] [:clusters [:vector :map]] [:bridges [:vector :map]] [:narrative :string] [:stats :map]]])

;; =============================================================================
;; Snapshot Diff (:kd/diff)
;; =============================================================================

(defn snapshot-diff
  "Compare two KG states and compute incremental diff.

   Input: {:keys [edges-a edges-b scope]}
     edges-a: collection of edges from snapshot A (older)
     edges-b: collection of edges from snapshot B (newer, or current)
   Output: {:nodes-added :nodes-removed :edges-added :edges-removed
            :confidence-changes :summary}

   Registry key: :kd/diff"
  [{:keys [edges-a edges-b scope]}]
  (let [edges-a (or edges-a [])
        edges-b (or edges-b (fetch-edges scope) [])
        adj-a (build-adjacency edges-a)
        adj-b (build-adjacency edges-b)
        nodes-a (:nodes adj-a)
        nodes-b (:nodes adj-b)
        nodes-added (clojure.set/difference nodes-b nodes-a)
        nodes-removed (clojure.set/difference nodes-a nodes-b)
        edges-a-set (set (map edge-identity-key edges-a))
        edges-b-set (set (map edge-identity-key edges-b))
        edges-added (clojure.set/difference edges-b-set edges-a-set)
        edges-removed (clojure.set/difference edges-a-set edges-b-set)
        ;; Confidence changes for edges present in both
        shared-keys (clojure.set/intersection edges-a-set edges-b-set)
        a-conf (into {} (map extract-edge-confidence) edges-a)
        b-conf (into {} (map extract-edge-confidence) edges-b)
        confidence-changes
        (for [k shared-keys
              :let [ca (get a-conf k 0.5)
                    cb (get b-conf k 0.5)]
              :when (not= ca cb)]
          {:edge k :old-confidence ca :new-confidence cb :delta (- cb ca)})]
    {:nodes-added (vec nodes-added)
     :nodes-removed (vec nodes-removed)
     :nodes-added-count (count nodes-added)
     :nodes-removed-count (count nodes-removed)
     :edges-added (vec edges-added)
     :edges-removed (vec edges-removed)
     :edges-added-count (count edges-added)
     :edges-removed-count (count edges-removed)
     :confidence-changes (vec confidence-changes)
     :summary (format "Since snapshot A: +%d nodes, -%d nodes, +%d edges, -%d edges, %d confidence changes"
                      (count nodes-added) (count nodes-removed)
                      (count edges-added) (count edges-removed)
                      (count confidence-changes))}))

(m/=> snapshot-diff [:=> [:cat :map] [:map [:nodes-added [:vector :any]] [:nodes-removed [:vector :any]] [:edges-added [:vector :any]] [:edges-removed [:vector :any]] [:confidence-changes [:vector :map]] [:summary :string]]])

;; =============================================================================
;; Full Digest (:kd/digest) — Orchestrator
;; =============================================================================

(defn full-digest
  "One-call convenience fn: rank → cluster → bridges → synthesize.

   Input: {:keys [scope limit format]}
     scope:  project-id or nil for all
     limit:  max nodes (default 30)
     format: \"ranked\" | \"clustered\" | \"narrative\" | \"full\" (default)
   Output: depends on format

   Registry key: :kd/digest"
  [{:keys [scope limit format] :as _params}]
  (let [limit-val (or limit default-digest-limit)
        fmt (or format "full")
        ranked (rank-nodes {:scope scope :limit limit-val})
        clusters (cluster-themes {:scope scope :limit 20})
        bridges (find-bridges {:scope scope :limit 10})
        digest (synthesize-digest {:top-nodes ranked
                                   :clusters clusters
                                   :bridges bridges
                                   :scope scope})]
    (case fmt
      "ranked"    {:top-nodes ranked :stats (:stats digest)}
      "clustered" {:clusters clusters :stats (:stats digest)}
      "narrative" {:narrative (:narrative digest) :stats (:stats digest)}
      ;; "full" or default
      digest)))

(m/=> full-digest [:=> [:cat :map] :map])

(comment
  ;; Example usage
  (rank-nodes {:scope "hive-mcp" :limit 10})
  ;; => [{:node-id "abc" :score 0.87 :breakdown {...}} ...]

  (cluster-themes {:scope "hive-mcp"})
  ;; => [{:theme "FP + DDD" :nodes [...] :coherence 0.85} ...]

  (find-bridges {:scope "hive-mcp"})
  ;; => [{:node-id "xyz" :bridge-score 2.4 :clusters-connected [...]} ...]

  (full-digest {:scope "hive-mcp" :limit 30 :format "full"})
  ;; => {:title "KG Digest: hive-mcp" :top-nodes [...] :clusters [...] ...}
  )
