;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.node2vec
  "Node2Vec / DeepWalk graph embeddings via PPMI + truncated SVD.

   Per Levy & Goldberg (2014), skipgram-with-negative-sampling is implicitly
   factorizing a shifted PMI matrix. Truncated SVD of the PPMI matrix
   yields mathematically equivalent embeddings without a neural net —
   closed-form, deterministic, no hyperparameter tuning beyond k.

   v1 pipeline:
     1. generate walk corpus (walks/generate-corpus)
     2. slide a window over each walk → count (focus, context) pairs
     3. build PPMI matrix
     4. SVD (Neanderthal) → top-k left singular vectors × √Σ_k = embeddings

   Embedding shape: {node-id ^doubles vector-of-k}. Cosine similarity
   between embeddings approximates random-walk co-occurrence likelihood.

   Caveats:
     - Memory: PPMI is n×n dense. Guard at n=5000 — above that, sparse
       SVD via ARPACK is required (deferred).
     - Full deep-diamond skipgram trainer with negative sampling is a
       follow-up (see plan + caveat kanban). PPMI/SVD is the closed-form
       baseline.
     - Persistence to milvus is delegated to caller (`persist-to-milvus!`
       below) so this ns has no hard milvus dep at compile time."
  (:require [hive-knowledge.graph-algos.algo.walks :as walks]
            [uncomplicate.commons.core :as ucc]
            [hive-dsl.result :as r]
            [hive-knowledge.graph-algos.schema :as gs]
            [malli.core :as m]))

(def ^:const default-dim           64)
(def ^:const default-window        5)
(def ^:const default-shift         1.0)
(def ^:const dense-guard-max-nodes 5000)

(defn- count-cooccurrences
  "Slide a symmetric window over each walk. Returns {[focus context] long}."
  [corpus window]
  (persistent!
   (reduce
    (fn [acc walk]
      (let [n (count walk)]
        (loop [i 0 acc' acc]
          (if (>= i n)
            acc'
            (let [focus (nth walk i)
                  lo    (max 0 (- i window))
                  hi    (min n (inc (+ i window)))]
              (recur
               (inc i)
               (loop [j lo acc'' acc']
                 (cond
                   (>= j hi) acc''
                   (= j i)   (recur (inc j) acc'')
                   :else
                   (let [k [focus (nth walk j)]]
                     (recur (inc j)
                            (assoc! acc'' k
                                    (inc (long (get acc'' k 0))))))))))))))
    (transient {})
    corpus)))

(defn- index-nodes
  [nodes]
  (let [v (vec (sort-by str nodes))]
    {:nodes v :idx (zipmap v (range)) :n (count v)}))

(defn- build-ppmi-buffer
  "Dense double[n*n] in column-major. PPMI[w,c] = max(log(P(w,c)/(P(w)P(c))) − shift, 0).
  NOTE: no primitive param hints — 5 args exceeds Clojure's 4-arg cap for
  primitive-hinted fns (caused a CompilerException); n is coerced locally."
  ^doubles [cooccur n _nodes idx shift]
  (let [n       (long n)
        total   (double (reduce + 0.0 (vals cooccur)))
        row-sum (double-array n)
        col-sum (double-array n)
        buf     (double-array (* n n))]
    ;; first pass: marginals
    (doseq [[[w c] cnt] cooccur]
      (when-let [iw (idx w)]
        (when-let [ic (idx c)]
          (aset row-sum iw (+ (aget row-sum iw) (double cnt)))
          (aset col-sum ic (+ (aget col-sum ic) (double cnt))))))
    ;; second pass: PPMI cells
    (doseq [[[w c] cnt] cooccur]
      (let [iw (long (idx w 0))
            ic (long (idx c 0))
            pwc (/ (double cnt) total)
            pw  (/ (aget row-sum iw) total)
            pc  (/ (aget col-sum ic) total)
            pmi (if (and (pos? pw) (pos? pc))
                  (Math/log (/ pwc (* pw pc)))
                  0.0)
            ppmi (max 0.0 (- pmi (double shift)))]
        (when (pos? ppmi)
          ;; col-major: col=ic, row=iw
          (aset buf (+ (* ic n) iw) ppmi))))
    buf))

(defn- svd-embeddings
  "Truncated SVD of PPMI → top-k embeddings. Uses Neanderthal linalg.

   Embedding[v] = U[v,:k] · √Σ[:k,:k].

   Returns {node-id double-array(k)}. Falls back to err on JVM lack of
   neanderthal linalg."
  [^doubles ppmi-buf nodes ^long n ^long k]
  (require '[uncomplicate.neanderthal.native])
  (require '[uncomplicate.neanderthal.core])
  (require '[uncomplicate.neanderthal.linalg])
  (let [nat (find-ns 'uncomplicate.neanderthal.native)
        nc  (find-ns 'uncomplicate.neanderthal.core)
        nl  (find-ns 'uncomplicate.neanderthal.linalg)
        dge (ns-resolve nat 'dge)
        ;; svd (non-mutating; boolean u?/vt? flags) computes U but not Vᵀ.
        ;; svd! is the PREALLOCATED-matrix variant [a sigma u vt] — passing
        ;; booleans to it casts Boolean→Matrix and throws. Use svd here.
        svd (ns-resolve nl 'svd)
        entry (ns-resolve nc 'entry)]
    (ucc/with-release [A (dge n n ppmi-buf)]
      (let [{:keys [sigma u vt]} (svd A true false)]
        (ucc/with-release [sigma sigma u u _vt vt]
          (let [k* (min k n)
                ;; sigma is a diagonal matrix — pull the first k diagonal entries
                sigma-sqrt (double-array k*)
                _ (dotimes [i k*]
                    (aset sigma-sqrt i (Math/sqrt (double (entry sigma i i)))))
                embeddings
                (persistent!
                 (loop [i 0 acc (transient {})]
                   (if (>= i n)
                     acc
                     (let [vec-k (double-array k*)]
                       (dotimes [j k*]
                         (aset vec-k j (* (double (entry u i j))
                                          (aget sigma-sqrt j))))
                       (recur (inc i) (assoc! acc (nodes i) vec-k))))))]
            embeddings))))))

(defn embed
  "Compute Node2Vec/DeepWalk embeddings for the edge graph.

   Pipeline: walks → co-occurrence counts → PPMI matrix → truncated SVD.

   opts:
     :walks-per-node :walk-length :seed → forwarded to walks/generate-corpus
     :p :q double → Node2Vec return/in-out bias, forwarded to
                    walks/generate-corpus (default 1.0 = uniform DeepWalk)
     :window long — co-occurrence window (default 5)
     :dim long    — embedding dimensions k (default 64)
     :shift double — PMI shift (default 1.0 = SPPMI per Levy/Goldberg)

   Returns Result<{:embeddings {node-id ^doubles}
                   :dim long :nodes long :walks long}>."
  ([edges weight-fn] (embed edges weight-fn nil))
  ([edges weight-fn {:keys [window dim shift] :as opts
                     :or   {window default-window
                            dim    default-dim
                            shift  default-shift}}]
   (r/rescue (r/err :node2vec/embed-failed)
     (let [walk-result (walks/generate-corpus edges weight-fn
                                              (select-keys opts [:walks-per-node :walk-length :seed :p :q]))]
       (if (r/err? walk-result)
         walk-result
         (let [{:keys [corpus nodes total-walks]} (:ok walk-result)
               {:keys [nodes idx ^long n]} (index-nodes nodes)]
           (cond
             (zero? n)
             (r/ok {:embeddings {} :dim dim :nodes 0 :walks 0})

             (> n dense-guard-max-nodes)
             (r/err :node2vec/dense-guard-exceeded
                    {:nodes n :max dense-guard-max-nodes
                     :hint "Use sparse ARPACK SVD (future kanban)."})

             :else
             (let [cooccur (count-cooccurrences corpus window)
                   ppmi-buf (build-ppmi-buffer cooccur n nodes idx shift)
                   embeddings (svd-embeddings ppmi-buf nodes n dim)]
               (r/ok {:embeddings embeddings
                      :dim        (min dim n)
                      :nodes      n
                      :walks      total-walks})))))))))

(m/=> embed [:function
             [:=> [:cat gs/Arcs gs/WeightFn] gs/EmbeddingsResult]
             [:=> [:cat gs/Arcs gs/WeightFn gs/Opts] gs/EmbeddingsResult]])

(defn cosine-similarity
  "Cosine similarity between two embedding vectors. Returns 0 on zero-norm."
  ^double [^doubles a ^doubles b]
  (let [n (alength a)]
    (loop [i 0 dot 0.0 na 0.0 nb 0.0]
      (if (>= i n)
        (let [denom (* (Math/sqrt na) (Math/sqrt nb))]
          (if (zero? denom) 0.0 (/ dot denom)))
        (let [ai (aget a i)
              bi (aget b i)]
          (recur (inc i) (+ dot (* ai bi)) (+ na (* ai ai)) (+ nb (* bi bi))))))))

(m/=> cosine-similarity [:=> [:cat gs/DoubleArray gs/DoubleArray] :double])

(defn nearest-neighbors
  "Top-n structurally-similar nodes to `seed-id` by embedding cosine.

   Returns [[node-id similarity] ...] sorted desc. Excludes seed itself."
  [embeddings seed-id n]
  (if-let [seed-vec (get embeddings seed-id)]
    (->> embeddings
         (keep (fn [[id v]]
                 (when (not= id seed-id)
                   [id (cosine-similarity seed-vec v)])))
         (sort-by (comp - second))
         (take n)
         vec)
    []))

(m/=> nearest-neighbors [:=> [:cat [:map-of :any gs/DoubleArray] :any nat-int?] [:vector [:tuple :any :double]]])

;; ============================================================================
;; Milvus persistence — pluggable hook (no hard dep at compile time)
;; ============================================================================

(defn persist-to-milvus!
  "Persist embeddings to milvus via requiring-resolve. Caller must have
   hive-milvus on classpath. Collection schema:
     id    string  primary
     embedding  float-vec  dim=dim

   Returns Result<{:inserted long}>. No-op + warn if milvus ns absent."
  ([embeddings collection-name]
   (persist-to-milvus! embeddings collection-name nil))
  ([embeddings collection-name _opts]
   (r/rescue (r/err :node2vec/milvus-persist-failed)
     (if-let [insert! (try (requiring-resolve 'hive-milvus.client/upsert-vectors!)
                           (catch Exception _ nil))]
       (let [batch (mapv (fn [[id vec-k]]
                           {:id id :embedding (vec vec-k)})
                         embeddings)]
         (insert! collection-name batch)
         (r/ok {:inserted (count batch) :collection collection-name}))
       (r/err :node2vec/milvus-client-unavailable
              {:hint "Add hive-milvus to deps or supply a custom persistence fn."})))))

(m/=> persist-to-milvus! [:function
                           [:=> [:cat [:map-of :any gs/DoubleArray] :string] gs/PersistResult]
                           [:=> [:cat [:map-of :any gs/DoubleArray] :string gs/Opts] gs/PersistResult]])
