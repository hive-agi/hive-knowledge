;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.leiden
  "Leiden community detection (Traag/Waltman 2019) — full multi-level port (v1.0).

   Supersedes the refinement-only v0.1 (which was Louvain Phase-1 + a per-community
   re-cluster, reported base-Louvain Q, and had NO aggregation). v1.0 is a
   from-paper port over a CSR graph with primitive-array kernels:

     level = fast local-move → refine (connected sub-communities) → aggregate,
     recursed until no coarse merge / max-levels / Q gain < ε.

   Design: CSR + mutable kernels + this pure façade (judge-panel synthesis
   2026-06-09, 'csr-perf' winner). See `leiden.csr` (read-only graph) and
   `leiden.kernel` (bang-suffixed mutate-only-owned-arrays kernels).

   Guarantees:
   - Aggregation phase (real multi-level, not just Phase-1).
   - Every returned multi-node community is internally CONNECTED (the Leiden
     headline theorem), via the refinement pass.
   - Modularity Q is the normalized Newman Q, recomputed on the FINAL labels
     over the level-0 graph (v0.1 reported base-Louvain Q).
   - Deterministic: dense-id sorted node order + smallest-id tie-breaks; labels
     are robust to edge reordering.
   - Q(leiden) ≥ Q(louvain) − ε on the same graph.

   Output shape is a drop-in replacement for the v0.1 detect-communities."
  (:require [hive-knowledge.graph-algos.algo.leiden.csr :as csr]
            [hive-knowledge.graph-algos.algo.leiden.kernel :as kernel]
            [hive-dsl.result :as r]
            [hive-knowledge.graph-algos.schema :as gs]
            [malli.core :as m]))

(def ^:const default-resolution 1.0)
(def ^:const default-max-iter   100)  ;; max local-move sweeps per level
(def ^:const default-max-levels 50)   ;; max aggregation levels

(defn detect-communities
  "Full Leiden community detection.

   opts:
     :resolution double — γ modularity resolution (default 1.0; >1 → smaller
                          communities, <1 → larger)
     :max-iter   long   — max local-move sweeps per level (default 100)
     :max-levels long   — max aggregation levels (default 50)
     :randomized? boolean — opt in to stochastic well-connected refinement
     :seed long — fixed per-run RNG seed, required unless :draw is injected
     :theta positive double — sampling temperature (default 0.01)
     :draw fn — injectable zero-argument uniform [0,1) RNG port; takes
                precedence over seed (for tests and caller-controlled streams)

   Returns Result<{:labels      {node-id community-id}
                   :modularity  double   (normalized Newman Q on final labels)
                   :communities int
                   :levels      int
                   :iters       int      (= :levels; back-compat with v0.1/Louvain)
                   :refinement  :leiden-v1.0}>."
  ([edges weight-fn] (detect-communities edges weight-fn nil))
  ([edges weight-fn {:keys [resolution max-iter max-levels randomized? seed draw theta]
                     :or   {resolution default-resolution
                            max-iter    default-max-iter
                            max-levels  default-max-levels
                            theta       0.01}}]
   (r/rescue (r/err :leiden/detect-failed)
     (let [built (csr/build edges weight-fn)]
       (if (r/err? built)
         built
         (let [g (:ok built)]
           (if (zero? (long (:n g)))
             (r/ok {:labels {} :modularity 0.0 :communities 0
                    :levels 0 :iters 0 :refinement :leiden-v1.0})
             (let [{:keys [labels modularity levels]}
                   (kernel/run-leiden g resolution max-iter max-levels
                                      (when randomized?
                                        {:randomized? true :seed seed :draw draw :theta theta}))
                   node->comm (csr/labels->node-map g labels)]
               (r/ok {:labels      node->comm
                      :modularity  modularity
                      :communities (count (distinct (vals node->comm)))
                      :levels      levels
                      :iters       levels
                      :refinement  :leiden-v1.0})))))))))

(m/=> detect-communities [:function
                          [:=> [:cat gs/Arcs gs/WeightFn] gs/LeidenResult]
                          [:=> [:cat gs/Arcs gs/WeightFn gs/Opts] gs/LeidenResult]])

(defn sweep-resolution
  "Run Leiden across a seq of γ resolution values and return the single partition
   with the highest modularity (ties → lowest γ, i.e. the coarsest partition).

   A pragmatic stand-in for principled resolution-limit selection: modularity is
   resolution-dependent, so scanning γ and keeping the best-Q partition avoids
   hard-coding a single γ. Returns Result<partition-map + :resolution>."
  ([edges weight-fn resolutions] (sweep-resolution edges weight-fn resolutions nil))
  ([edges weight-fn resolutions opts]
   (r/rescue (r/err :leiden/sweep-failed)
     (let [results (for [gamma resolutions
                         :let  [res (detect-communities
                                     edges weight-fn (assoc opts :resolution gamma))]
                         :when (not (r/err? res))]
                     (assoc (:ok res) :resolution gamma))
           best (reduce (fn [best cur]
                          (cond
                            (nil? best) cur
                            (> (:modularity cur) (:modularity best)) cur
                            (and (== (:modularity cur) (:modularity best))
                                 (< (:resolution cur) (:resolution best))) cur
                            :else best))
                        nil
                        results)]
       (if (nil? best)
         (r/err :leiden/sweep-empty {:resolutions (vec resolutions)})
         (r/ok best))))))

(m/=> sweep-resolution [:function
                        [:=> [:cat gs/Arcs gs/WeightFn [:sequential number?]] gs/LeidenSweepResult]
                        [:=> [:cat gs/Arcs gs/WeightFn [:sequential number?] gs/Opts] gs/LeidenSweepResult]])
