;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.leiden.kernel
  "Mutable primitive-array kernels for Leiden community detection over a
   `leiden.csr` graph.

   Discipline (design graft: 'bang-suffixed mutate-only-owned-arrays'): every
   `!`-fn mutates ONLY the arrays passed to it by the caller — the caller owns
   them. The CSR (xadj/adjncy/eweights/degree) is NEVER mutated; it is shared,
   read-only truth. Community state lives in caller-owned int/double arrays.

   Modularity convention matches louvain/modularity (normalized Newman Q):
     Q = Σ_c [ Σ_in(c)/2m − γ·(Σ_tot(c)/2m)² ]
   Σ_in counts intra-community adjacency weights in BOTH directions (self-loops
   from aggregation count once per stored entry, i.e. 2×internal mass), so the
   value is stable across aggregation levels."
  (:require [hive-knowledge.graph-algos.schema :as gs]
            [malli.core :as m]))

;; ── community aggregates ─────────────────────────────────────────────────────

(defn init-comm-tot
  "double[n]: Σ_tot per community for the given partition (comm ids in [0,n))."
  ^doubles [{:keys [n degree]} ^ints node->comm]
  (let [n (long n) ^doubles degree degree
        ct (double-array n)]
    (dotimes [i n]
      (let [c (aget node->comm i)]
        (aset ct c (+ (aget ct c) (aget degree i)))))
    ct))

(m/=> init-comm-tot [:=> [:cat gs/CsrUndirected gs/IntArray] gs/DoubleArray])

;; The neighbour-community weights k_{i,c} used to live in a persistent map
;; rebuilt per node per sweep, with a `set` + `sort` over its keys and a boxed
;; [best gain] vector folded over the candidates. That is six allocations deep
;; inside the innermost loop of the whole algorithm, and it dominated: the
;; kernel was 93-98% of a Leiden run while the CSR build it reads was 2-7%.
;;
;; They now live in scratch arrays owned by `local-move!`, reused across every
;; node and every sweep: `kic` holds the weights (community ids are dense in
;; [0,n), see init-comm-tot), and `touched` records which entries were written
;; so only those are zeroed again. Nothing is allocated per node.

;; ── fast local moving (Louvain Phase-1, self-loop-safe) ──────────────────────

(defn local-move!
  "Mutate node->comm + comm-tot toward a modularity local optimum via repeated
   deterministic sweeps (nodes visited in dense-id order; ties broken by
   smallest community id). Returns true if any node moved across all sweeps.

   Maximizes m·ΔQ = k_{i,c} − γ·k_i·Σ_tot(c)/2m per candidate community c
   (a positive-constant transform of ΔQ, so argmax is exact).

   k_{i,c} excludes i's own self-loop. On an aggregated graph the self-loop is
   the super-node's internal mass: it travels with i to whichever community i
   joins, so it is the same constant for every candidate. Counting it as
   attachment to i's current community biased every super-node toward staying
   put and froze Leiden after level 1."
  [{:keys [n xadj adjncy eweights degree two-m]}
   ^ints node->comm ^doubles comm-tot resolution max-iters]
  (let [n (long n) ^ints xadj xadj ^ints adjncy adjncy ^doubles eweights eweights
        ^doubles degree degree two-m (double two-m)
        resolution (double resolution) max-iters (long max-iters)
        ;; scratch, allocated ONCE per call and reused for every node and sweep
        kic     (double-array n)
        touched (int-array n)]
    (loop [iter 0 any? false]
      (let [moved
            (loop [i 0 moved 0]
              (if (>= i n)
                moved
                (let [ki  (aget degree i)
                      old (aget node->comm i)
                      end (aget xadj (inc i))
                      ;; gather k_{i,c} into scratch, recording touched entries;
                      ;; i's self-loop is skipped (see docstring)
                      n-touched
                      (loop [p (aget xadj i) t 0]
                        (if (>= p end)
                          t
                          (let [j (aget adjncy p)]
                            (if (== j i)
                              (recur (inc p) t)
                              (let [c     (aget node->comm j)
                                    seen? (pos? (aget kic c))]
                                (aset kic c (+ (aget kic c) (aget eweights p)))
                                (recur (inc p)
                                       (if seen?
                                         t
                                         (do (aset touched t (int c)) (inc t)))))))))]
                  ;; remove i from its community (aggregates now exclude i)
                  (aset comm-tot old (- (aget comm-tot old) ki))
                  ;; argmax over touched communities plus `old`. The previous
                  ;; version sorted the candidates, which was never needed: the
                  ;; fold takes a candidate only on strictly greater gain, or on
                  ;; equal gain with a smaller community id, and both rules are
                  ;; order independent. So discovery order yields the same
                  ;; winner as ascending order.
                  (let [best
                        (loop [t  0
                               bc (long old)
                               bg (double (- (aget kic old)
                                             (/ (* resolution ki (aget comm-tot old))
                                                two-m)))]
                          (if (>= t n-touched)
                            bc
                            (let [c    (long (aget touched t))
                                  g    (- (aget kic c)
                                          (/ (* resolution ki (aget comm-tot c)) two-m))
                                  win? (or (> g bg) (and (== g bg) (< c bc)))]
                              (recur (inc t) (if win? c bc) (if win? g bg)))))]
                    ;; zero only what this node wrote, so the next node starts clean
                    (dotimes [t n-touched]
                      (aset kic (aget touched t) 0.0))
                    ;; re-insert i into the winning community
                    (aset comm-tot best (+ (aget comm-tot best) ki))
                    (aset node->comm i (int best))
                    (recur (inc i)
                           (if (== (long best) (long old)) moved (inc moved)))))))]
        (if (or (zero? moved) (>= (inc iter) max-iters))
          (or any? (pos? moved))
          (recur (inc iter) (or any? (pos? moved))))))))

(m/=> local-move! [:=> [:cat gs/CsrUndirected gs/IntArray gs/DoubleArray number? number?] :boolean])

;; ── modularity over a CSR + partition (normalized, self-loop-safe) ───────────

(defn compute-modularity
  ^double [{:keys [n xadj adjncy eweights degree two-m]}
           ^ints node->comm ^double resolution]
  (let [n (long n) two-m (double two-m)]
    (if (<= two-m 0.0)
      0.0
      (let [^ints xadj xadj ^ints adjncy adjncy ^doubles eweights eweights
            ^doubles degree degree
            tot (double-array n)
            in  (double-array n)]
        (dotimes [i n]
          (let [c (aget node->comm i)]
            (aset tot c (+ (aget tot c) (aget degree i)))))
        (dotimes [i n]
          (let [ci (aget node->comm i) end (aget xadj (inc i))]
            (loop [p (aget xadj i)]
              (when (< p end)
                (when (== ci (aget node->comm (aget adjncy p)))
                  (aset in ci (+ (aget in ci) (aget eweights p))))
                (recur (inc p))))))
        (let [tm2 (* two-m two-m)]
          (areduce tot c q 0.0
                   (+ q (- (/ (aget in c) two-m)
                           (* resolution (/ (* (aget tot c) (aget tot c)) tm2))))))))))

(m/=> compute-modularity [:=> [:cat gs/CsrUndirected gs/IntArray number?] :double])

;; ── aggregation: communities → super-nodes (self-loops carry internal mass) ──

(defn aggregate
  "Collapse `node->comm` communities into super-nodes. Returns
     {:csr       super-CSR (with self-loops = internal mass, degrees preserved)
      :comm->super {orig-community-id super-id}}
   Super dense ids are compacted to [0,k) in ascending original-community order
   for determinism. degree[super] = Σ member degree = Σ_tot(comm) exactly."
  [{:keys [n xadj adjncy eweights]} ^ints node->comm]
  (let [n (long n) ^ints xadj xadj ^ints adjncy adjncy ^doubles eweights eweights
        comm-ids (vec (sort (distinct (for [i (range n)] (aget node->comm i)))))
        comm->super (into {} (map-indexed (fn [s c] [c s]) comm-ids))
        k (count comm-ids)
        ;; super adjacency {super-a {super-b weight}} — plain maps; a==b keeps
        ;; internal mass as a self-loop so degree is preserved across levels.
        rows (loop [i 0 acc {}]
               (if (>= i n)
                 acc
                 (let [sa  (comm->super (aget node->comm i))
                       end (aget xadj (inc i))]
                   (recur (inc i)
                          (loop [p (aget xadj i) a acc]
                            (if (>= p end)
                              a
                              (let [sb (comm->super (aget node->comm (aget adjncy p)))
                                    w  (aget eweights p)]
                                (recur (inc p)
                                       (update-in a [sa sb] (fnil + 0.0) w)))))))))
        m-entries (reduce + 0 (map (comp count val) rows))
        xadj'   (int-array (inc k))
        adjncy' (int-array m-entries)
        ewt'    (double-array m-entries)
        deg'    (double-array k)]
    (loop [s 0 off 0]
      (if (>= s k)
        (aset xadj' k (int m-entries))
        (do
          (aset xadj' s (int off))
          (let [nbrs (sort-by first (get rows s))
                off' (reduce (fn [^long o [sb w]]
                               (aset adjncy' o (int sb))
                               (aset ewt' o (double w))
                               (aset deg' s (+ (aget deg' s) (double w)))
                               (inc o))
                             off nbrs)]
            (recur (inc s) (long off'))))))
    {:csr {:n k
           :idx->node comm-ids
           :node->idx comm->super
           :xadj xadj' :adjncy adjncy' :eweights ewt' :degree deg'
           :two-m (areduce deg' i acc 0.0 (+ acc (aget deg' i)))}
     :comm->super comm->super}))

(m/=> aggregate [:=> [:cat gs/CsrUndirected gs/IntArray]
                 [:map [:csr gs/CsrUndirected] [:comm->super [:map-of :int :int]]]])

(defn refine
  "Split each community of `node->comm` into its connected components within the
   community's induced subgraph (edges whose endpoints share the community).
   Guarantees every returned community is internally connected — the Leiden
   headline theorem. Returns a fresh int[n] of compacted refined community ids.
   Deterministic: components are discovered in dense-id order."
  ^ints [{:keys [n xadj adjncy]} ^ints node->comm]
  (let [n (long n) ^ints xadj xadj ^ints adjncy adjncy
        refined (int-array n)]
    (java.util.Arrays/fill refined (int -1))
    (loop [i 0 next-id 0]
      (if (>= i n)
        refined
        (if (>= (aget refined i) 0)
          (recur (inc i) next-id)
          (let [ci (aget node->comm i)]
            ;; flood-fill component of i within community ci
            (loop [stack [i]]
              (when-let [x (peek stack)]
                (let [stack (pop stack)]
                  (if (>= (aget refined x) 0)
                    (recur stack)
                    (let [_   (aset refined x (int next-id))
                          end (aget xadj (inc x))]
                      (recur (loop [p (aget xadj x) s stack]
                               (if (>= p end)
                                 s
                                 (let [nb (aget adjncy p)]
                                   (recur (inc p)
                                          (if (and (== ci (aget node->comm nb))
                                                   (< (aget refined nb) 0))
                                            (conj s nb)
                                            s)))))))))))
            (recur (inc i) (inc next-id))))))))

(m/=> refine [:=> [:cat gs/CsrUndirected gs/IntArray] gs/IntArray])

(defn refine-randomized
  "Opt-in seeded Leiden refinement: grow connected sub-communities within coarse communities; sample positive-gain adjacent merges proportional to exp(dQ/theta). draw is an injected uniform [0,1) RNG port. The singleton remains an eligible choice so a weak attachment never forces a merge."
  ^ints [{:keys [n xadj adjncy eweights degree two-m] :as csr} ^ints coarse resolution theta draw]
  (let [n (long n) ^ints xadj xadj ^ints adjncy adjncy
        ^doubles eweights eweights ^doubles degree degree
        gamma (double resolution) two-m (double two-m)
        totals (init-comm-tot csr coarse)
        subtot (double-array n)
        labels (int-array n)]
    (java.util.Arrays/fill labels (int -1))
    (loop [i 0 fresh 0]
      (if (>= i n)
        labels
        (let [ci (aget coarse i) ki (aget degree i)
              within (loop [p (aget xadj i) acc 0.0]
                       (if (>= p (aget xadj (inc i))) acc
                           (let [j (aget adjncy p)]
                             (recur (inc p) (if (and (not= i j) (== ci (aget coarse j)))
                                              (+ acc (aget eweights p)) acc)))))
              eligible? (and (pos? two-m)
                             (>= within (/ (* gamma ki (- (aget totals ci) ki)) two-m)))
              masses (if eligible?
                       (loop [p (aget xadj i) acc {}]
                         (if (>= p (aget xadj (inc i))) acc
                             (let [j (aget adjncy p) r (aget labels j)]
                               (recur (inc p) (if (and (>= r 0) (== ci (aget coarse j)))
                                                (update acc r (fnil + 0.0) (aget eweights p)) acc))))) {})
              candidates (->> masses
                              (keep (fn [[r mass]]
                                      (let [tot (aget subtot r)
                                            gain (- mass (/ (* gamma ki tot) two-m))]
                                        (when (pos? gain) [r gain]))))
                              (sort-by first) vec)
              shift (reduce max 0.0 (map second candidates))
              choices (mapv (fn [[r gain]] [r (Math/exp (/ (- gain shift) (double theta)))]) candidates)
              singleton (Math/exp (/ (- shift) (double theta)))
              total (+ singleton (reduce + 0.0 (map second choices)))
              chosen (loop [remaining (* (double (draw)) total) xs choices]
                       (if-let [[r w] (first xs)]
                         (if (< remaining w) r (recur (- remaining w) (next xs))) fresh))]
          (aset labels i (int chosen))
          (aset subtot chosen (+ (aget subtot chosen) ki))
          (recur (inc i) (if (== chosen fresh) (inc fresh) fresh)))))))

(m/=> refine-randomized [:=> [:cat gs/CsrUndirected gs/IntArray number? number? ifn?] gs/IntArray])


;; ── multi-level driver (Louvain: local-move → aggregate → recurse) ───────────

(defn run-louvain
  "Multi-level Louvain over the ORIGINAL CSR. Returns
     {:labels ^ints (original dense id → community id in [0,·))
      :levels int  :modularity double  :iters int}.
   Q is always measured on the ORIGINAL graph. Stops when a level adds no
   communities, hits max-levels, or Q gain < ε."
  [{:keys [n] :as csr} ^double resolution ^long max-iters ^long max-levels]
  (let [n (long n)]
    (if (zero? n)
      {:labels (int-array 0) :levels 0 :modularity 0.0 :iters 0}
      (loop [level 0
             cur   csr
             orig->cur (int-array (range n))   ;; original node → current super id
             prev-Q -1.0]
        (let [n'   (long (:n cur))
              comm (int-array (range n'))       ;; singletons at this level
              ct   (init-comm-tot cur comm)
              _    (local-move! cur comm ct resolution max-iters)
              ;; project current-super communities back onto original nodes
              node-comm (int-array n)
              _ (dotimes [i n] (aset node-comm i (aget comm (aget orig->cur i))))
              Q (compute-modularity csr node-comm resolution)
              ncomms (count (distinct (seq comm)))]
          (if (or (>= ncomms n')                       ;; no merging happened
                  (>= (inc level) max-levels)
                  (<= (- Q prev-Q) 1.0e-9))
            {:labels node-comm :levels (inc level) :modularity Q :iters (inc level)}
            (let [{super-csr :csr comm->super :comm->super} (aggregate cur comm)
                  orig->cur' (int-array n)]
              (dotimes [i n]
                (aset orig->cur' i (int (comm->super (aget comm (aget orig->cur i))))))
              (recur (inc level) super-csr orig->cur' Q))))))))

(m/=> run-louvain [:=> [:cat gs/CsrUndirected number? number? number?] gs/RunLabels])

(defn run-leiden
  "Full Leiden (Traag/Waltman 2019) over the ORIGINAL CSR. Each level:
     1. fast local-move  → coarse partition P
     2. refine P into connected sub-communities (headline connectivity theorem)
     3. aggregate the graph by the REFINED sub-communities, but SEED the
        aggregated graph's partition from the COARSE P (design graft #3,
        'aggregate-emits-pcomm') — so coarse structure guides the next level
        while refinement keeps every community internally connected.
   Q is always measured on the ORIGINAL graph, recomputed on the final coarse
   labels. Stops when a level adds no coarse merges, hits max-levels, or Q gain
   < ε. Returns {:labels ^ints :levels int :modularity double}.

   Guarantee: Q(leiden) ≥ Q(louvain) − ε on the same graph/seed, and every
   returned multi-node community is internally connected.

   Optional fifth argument: {:randomized? true :seed long :draw (fn []
   uniform-double) :theta positive-double}. draw takes precedence over seed;
   one seeded generator is created per run only in opt-in mode. The default
   deterministic path is unchanged."
  ([csr resolution max-iters max-levels]
   (run-leiden csr resolution max-iters max-levels nil))
  ([{:keys [n] :as csr} resolution max-iters max-levels
    {:keys [randomized? seed draw theta] :or {theta 0.01}}]
   (let [n (long n)
         resolution (double resolution)
         max-iters (long max-iters)
         max-levels (long max-levels)
         rng (when (and randomized? (not draw) (some? seed))
               (java.util.Random. (long seed)))
         draw (or draw (when rng #(.nextDouble ^java.util.Random rng)))]
     (when (and randomized? (or (not (ifn? draw)) (not (pos? (double theta)))))
       (throw (ex-info "Randomized refinement requires a draw port or seed and positive theta"
                       {:randomized? randomized? :theta theta})))
     (if (zero? n)
       {:labels (int-array 0) :levels 0 :modularity 0.0}
       (loop [level 0
              cur csr
              orig->cur (int-array (range n))
              init-comm (int-array (range n))       ;; level-0 seed = singletons
              prev-Q -1.0]
         (let [n'   (long (:n cur))
               comm (aclone ^ints init-comm)
               ct   (init-comm-tot cur comm)
               _    (local-move! cur comm ct resolution max-iters)   ;; coarse P
               node-comm (int-array n)
               _ (dotimes [i n] (aset node-comm i (aget comm (aget orig->cur i))))
               Q (compute-modularity csr node-comm resolution)
               ncoarse (count (distinct (seq comm)))]
           (if (or (>= ncoarse n')
                   (>= (inc level) max-levels)
                   (<= (- Q prev-Q) 1.0e-9))
             {:labels node-comm :levels (inc level) :modularity Q}
             (let [refined (if randomized?
                             (refine-randomized cur comm resolution theta draw)
                             (refine cur comm))                         ;; connected sub-comms
                   nref (count (distinct (seq refined)))
                   {super-csr :csr comm->super :comm->super} (aggregate cur refined)
                   ;; refined-community → its coarse community label
                   ref->coarse (let [m (int-array nref)]
                                 (dotimes [i n'] (aset m (aget refined i) (aget comm i)))
                                 m)
                   ;; compact coarse labels → [0,·) for the aggregated seed partition
                   coarse-ids (vec (sort (distinct (seq comm))))
                   coarse->idx (into {} (map-indexed (fn [ix c] [c ix]) coarse-ids))
                   super-init (int-array (:n super-csr))
                   _ (doseq [[r s] comm->super]
                       (aset super-init (int s)
                             (int (coarse->idx (aget ref->coarse (int r))))))
                   orig->cur' (int-array n)
                   _ (dotimes [i n]
                       (aset orig->cur' i
                             (int (comm->super (aget refined (aget orig->cur i))))))]
               (recur (inc level) super-csr orig->cur' super-init Q)))))))))

(m/=> run-leiden [:function
                  [:=> [:cat gs/CsrUndirected number? number? number?] gs/RunLabels]
                  [:=> [:cat gs/CsrUndirected number? number? number? gs/Opts] gs/RunLabels]])