;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.activation.spread
  "The `:spread` resolution strategy: seed by tag/type, then let activation flow
   outward over the knowledge graph.

   `graph.activation` has implemented relation-weighted spreading activation
   (a Personalized PageRank variant) since long before the activation engine
   existed, and nothing on the per-tool-call path ever called it. This is the
   wiring, plus the ONE thing that wiring needs and the batch callers did not:
   a bound.

   ## Why the bound is the design, not a tuning knob

   `graph.subgraph` feeds `activate` from `fetch-kg-edges`, which pulls every
   edge in a scope. That is correct for a query somebody typed and waits on. It
   is unusable here: this runs on EVERY tool call, and the store holds ~1.2M
   edges. So the neighbourhood is walked from the seeds outward and capped
   three ways (`seed-cap`, `per-node-edge-cap`, `total-edge-cap`), and the walk
   stops at `default-depth` hops.

   The statistical tier (`:co-accessed`, `:projects-to`, `:relates`) is ~76% of
   the graph and is EXCLUDED unless a goal names its own `:relations`. That is
   `graph.navigate.traverse`'s rule, read from the same `edge-tiers` source, so
   the two walkers cannot drift into disagreeing about what a machine
   coincidence is.

   Registers itself on load: `(defmethod resolver/resolve-ids :spread ...)`.
   Requiring this namespace is what makes `{:kind :spread}` resolvable, and
   nothing needs to be told it exists.

   Total: every failure degrades to the seeds, and a seedless goal to []."
  (:require [hive-knowledge.activation.resolver :as resolver]
            [hive-knowledge.graph.activation :as act]
            [hive-knowledge.graph.edge-tiers :as et]
            [hive-knowledge.graph.navigate.lookup :as lookup]
            [taoensso.timbre :as log]
            [malli.core :as m]))

(def default-bounds
  "Caps that keep one spread affordable on a per-tool-call path.

   `seed-cap` bounds the walk's starting set, `per-node-edge-cap` bounds a hub
   (a heavily co-accessed axiom has thousands of incident edges), and
   `total-edge-cap` bounds the whole adjacency the spread runs over."
  {:seed-cap          8
   :per-node-edge-cap 60
   :total-edge-cap    400
   :depth             1
   :min-confidence    0.0})

(def default-activation-opts
  "Spreading-activation parameters for the per-call path.

   `min-activation` is higher than `graph.activation`'s 0.1 default on purpose:
   the batch caller wants a broad subgraph to cluster, this one wants the few
   entries worth spending an agent's context on.

   CONSEQUENCE, measured, and the reason it is written down rather than left to
   be discovered: at this threshold a one-hop statistical edge cannot activate
   anything. `:co-accessed` weighs 0.2, so one hop scores 0.85 * 1.0 * 0.2 =
   0.17, under 0.25. A goal that opts into that tier with `:relations
   [:co-accessed]` and changes nothing else therefore resolves to its seeds and
   NOTHING ELSE, which reads exactly like an empty neighbourhood. Opting in
   means lowering the bar too:

     {:relations [:co-accessed] :activation {:min-activation 0.15}}"
  {:damping        0.85
   :max-iterations 6
   :min-activation 0.25
   :max-nodes      24})

(defn relation-filter
  "Edge-quality options for one spread.

   A goal that names `:relations` gets exactly those. A goal that does not gets
   everything EXCEPT the statistical tier, whose definition is read from
   `edge-tiers` rather than restated here."
  [goal bounds]
  (let [rels (when (seq (:relations goal))
               (set (map keyword (:relations goal))))]
    (cond-> {:min-confidence (:min-confidence bounds)}
      rels       (assoc :relations rels)
      (not rels) (assoc :exclude-relations (et/statistical-relations)))))

(defprotocol IEdgeSource
  "Port: every KG edge incident to one node.

   The spread's ONLY reach outside itself. Naming it makes the walk testable
   with a stub that can also RECORD what it was asked for, which is the only
   way to assert that the caps and the breadth-first order actually hold: no
   redefinition of `lookup/adjacent-edges` can report which nodes were visited
   or in what order."
  (-incident [this node-id] "Edges with `node-id` as an endpoint, unfiltered."))

(defrecord LookupEdgeSource []
  IEdgeSource
  (-incident [_ node-id]
    (try
      (vec (lookup/adjacent-edges node-id :both))
      (catch Throwable t
        (log/debug t "activation/spread: no edges for" node-id)
        []))))

(def ^:dynamic *edge-source*
  "The IEdgeSource the walk resolves through, read at CALL time.

   Dynamic rather than a parameter so `spread-from` and the resolver method
   inherit the seam without growing an argument no caller has an opinion about.
   Read per call, so this is a seam and not Capture-by-Var."
  (->LookupEdgeSource))

(defn incident-edges
  "Edges incident to `node-id` that survive `filter-opts`, at most
   `per-node-edge-cap`.

   Returns [] when the source throws, which is the same answer as an isolated
   node and is the answer this path wants: a spread that cannot look degrades
   to its seeds, never to an exception.

   The catch lives HERE, at the call site of the port, and not only inside
   `LookupEdgeSource`. An IEdgeSource is an open extension point: the walk has
   to be robust to any implementation, including one it did not write. Relying
   on the shipped adapter's own catch made the claim true of that adapter
   rather than of the walk, and a stub that throws is what showed the
   difference."
  [node-id filter-opts per-node-edge-cap]
  (try
    (into []
          (take per-node-edge-cap)
          (lookup/filter-edges (-incident *edge-source* node-id) filter-opts))
    (catch Throwable t
      (log/debug t "activation/spread: no edges for" node-id)
      [])))

(defn neighbourhood
  "Edges within `depth` hops of `seeds`, capped at `total-edge-cap`.

   Breadth-first and duplicate-free: a node already walked is never expanded
   again, so a cycle costs one visit rather than an unbounded walk. The cap is
   checked between frontiers, so the answer is always a whole hop's worth of a
   prefix of the graph rather than an arbitrary truncation mid-node."
  [seeds {:keys [depth per-node-edge-cap total-edge-cap] :as _bounds} filter-opts]
  (loop [frontier (vec (distinct seeds))
         visited  #{}
         edges    []
         hop      0]
    (if (or (>= hop depth) (empty? frontier) (>= (count edges) total-edge-cap))
      (vec (take total-edge-cap edges))
      (let [fresh (remove visited frontier)
            hop-edges (into [] (mapcat #(incident-edges % filter-opts per-node-edge-cap)) fresh)
            visited' (into visited fresh)
            next-frontier (into []
                                (comp (mapcat act/edge-endpoints)
                                      (remove visited')
                                      (distinct))
                                hop-edges)]
        (recur next-frontier visited' (into edges hop-edges) (inc hop))))))

(defn walk
  "One bounded spread from `seeds` under `goal`.

   Returns `{:seeds [id] :adjacency {id [{:target :weight :relation}]}
             :scores {id activation}}`, or nil when there is nothing to walk.
   `:scores` excludes the seeds: a seed's own activation is an input, not a
   finding.

   The single source both `spread-from` and `ring` project from, so the ids one
   pins and the ids the other proposes can never come from two different walks
   of the graph."
  [seeds goal]
  (let [bounds (merge default-bounds (:bounds goal))
        seeds* (vec (take (:seed-cap bounds) (distinct seeds)))]
    (when (seq seeds*)
      (let [edges (neighbourhood seeds* bounds (relation-filter goal bounds))]
        (if (empty? edges)
          {:seeds seeds* :adjacency {} :scores {}}
          (let [adjacency (act/build-weighted-adjacency edges)
                opts (merge default-activation-opts (:activation goal))
                scored (act/activate adjacency (zipmap seeds* (repeat 1.0)) opts)
                seed-set (set seeds*)]
            {:seeds seeds*
             :adjacency adjacency
             :scores (into {} (remove (comp seed-set key)) scored)}))))))

(defn strongest-relation
  "The relation on the edge that actually CARRIED activation into `node-id`,
   or nil.

   Ranked by `activation(neighbour) * weight`, which is the same quantity
   `graph.activation` propagates, so `:via` names the edge the score came
   through. Ranking by raw weight instead points AWAY from the seeds at depth
   2 and beyond: a node one hop from a seed would be explained by its heaviest
   edge to something further out, which is the opposite of the question `:via`
   answers (\"why am I being offered this\").

   A seed's activation is 1.0, so a neighbour of a seed is explained by its
   edge to that seed unless something further out genuinely outweighs it."
  [adjacency scores seed-set node-id]
  (->> (get adjacency node-id)
       (keep (fn [{:keys [target weight relation]}]
               (when-let [act (cond
                                (contains? seed-set target) 1.0
                                (contains? scores target) (double (get scores target)))]
                 [(* act (double weight)) relation])))
       (sort-by first >)
       first
       second))

(defn ring
  "Activated NON-seed ids as proposals, strongest first, at most `limit`.

   Each is `{:id :score :via}`. This is what makes activation progressive: the
   seeds are what the rule asked for and get pinned, the ring is what sits one
   step further out and is merely OFFERED, so the agent decides whether it is
   worth the context."
  [seeds goal limit]
  (if-let [{:keys [adjacency scores] :as w} (walk seeds goal)]
    (let [seed-set (set (:seeds w))]
      (into []
            (comp (map (fn [[id score]]
                         {:id id
                          :score (double score)
                          :via (strongest-relation adjacency scores seed-set id)}))
                  (take limit))
            (sort-by val > scores)))
    []))

(defn spread-from
  "Ids activated by spreading from `seeds`, strongest first, at most `limit`.

   The seeds themselves are included and rank first: they are what the goal
   actually asked for, and the spread's job is to say what ELSE is close, not
   to displace them."
  [seeds goal limit]
  (if-let [{:keys [scores] :as w} (walk seeds goal)]
    (vec (take limit (concat (:seeds w) (map key (sort-by val > scores)))))
    []))

(defmethod resolver/resolve-ids :spread
  [goal limit]
  (try
    (spread-from (resolver/seed-ids goal) goal limit)
    (catch Throwable t
      (log/debug t "activation/spread: threw; falling back to seeds")
      (vec (take limit (resolver/seed-ids goal))))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Bounds
  "Spread caps, as merged over `default-bounds`."
  [:map
   [:seed-cap {:optional true} [:int {:min 0}]]
   [:per-node-edge-cap {:optional true} [:int {:min 0}]]
   [:total-edge-cap {:optional true} [:int {:min 0}]]
   [:depth {:optional true} [:int {:min 0}]]
   [:min-confidence {:optional true} [:maybe number?]]])

(def FilterOpts
  "Edge-quality options handed to `lookup/filter-edges`."
  [:map
   [:min-confidence [:maybe number?]]
   [:relations {:optional true} [:set :keyword]]
   [:exclude-relations {:optional true} [:set :keyword]]])

(def KgEdge
  "A KG edge in the namespaced spelling the store emits."
  [:map
   [:kg-edge/from :any]
   [:kg-edge/to :any]
   [:kg-edge/relation {:optional true} :keyword]
   [:kg-edge/confidence {:optional true} [:maybe number?]]])

(def Adjacency
  [:map-of :any [:sequential [:map [:target :any] [:weight number?] [:relation :any]]]])

(def Walk
  [:map
   [:seeds [:vector :any]]
   [:adjacency Adjacency]
   [:scores [:map-of :any number?]]])

(def RingEntry [:map [:id :any] [:score :double] [:via [:maybe :keyword]]])

(m/=> relation-filter [:=> [:cat [:maybe :map] Bounds] FilterOpts])
(m/=> incident-edges [:=> [:cat :any FilterOpts [:int {:min 0}]] [:vector KgEdge]])
(m/=> neighbourhood [:=> [:cat [:sequential :any] Bounds FilterOpts] [:vector KgEdge]])
(m/=> walk [:=> [:cat [:sequential :any] [:maybe :map]] [:maybe Walk]])
(m/=> strongest-relation [:=> [:cat Adjacency [:map-of :any number?] [:set :any] :any] :any])
(m/=> ring [:=> [:cat [:sequential :any] [:maybe :map] [:int {:min 0}]] [:vector RingEntry]])
(m/=> spread-from [:=> [:cat [:sequential :any] [:maybe :map] [:int {:min 0}]] [:vector :any]])
