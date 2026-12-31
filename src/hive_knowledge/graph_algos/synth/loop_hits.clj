;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.synth.loop-hits
  "ISynthLoop: compute HITS hubs+authorities, persist to :synth/hits-hub
   and :synth/hits-auth.

   Maps onto schema/abstraction-levels (L1-L4):
   - Expect L4 axioms = high authority (many in-edges from refining memories)
   - Expect navigation memories (pointer-of-pointers axiom 20260506224904) = high hub"
  (:require [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.algo.hits :as hits]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-knowledge.graph-algos.synth.schema :as s]))

(def ^:const loop-name :hits)

(def hits-store
  "Authoritative HITS scores: {:hub {id score} :auth {id score}}."
  (atom {:hub {} :auth {}}))

(defn lookup-hub
  [node-id]
  (get-in @hits-store [:hub node-id] 0.0))

(defn lookup-auth
  [node-id]
  (get-in @hits-store [:auth node-id] 0.0))

(defn top-hubs
  [n]
  (->> (:hub @hits-store)
       (sort-by (comp - val))
       (take n)
       vec))

(defn top-authorities
  [n]
  (->> (:auth @hits-store)
       (sort-by (comp - val))
       (take n)
       vec))

(defrecord HitsLoop [reader weights writer]
  p/ISynthLoop
  (-loop-name [_] loop-name)
  (-run [_ snapshot opts]
    (let [edges  (p/-edges reader snapshot)
          result (hits/compute edges
                               (partial p/-weight weights)
                               (select-keys opts [:max-iter :tol]))]
      (if (r/err? result)
        result
        (let [{:keys [hub auth iters converged?]} (:ok result)]
          (reset! hits-store {:hub hub :auth auth})
          (when writer
            (p/-batch-write
             writer
             (into []
                   (mapcat (fn [[id h]]
                             [{:id id :attr :synth/hits-hub  :value (double h)}
                              {:id id :attr :synth/hits-auth :value (double (get auth id 0.0))}]))
                   hub)))
          (r/ok {:loop loop-name
                 :iters iters
                 :converged? converged?
                 :nodes (count hub)}))))))

(defn make-loop
  ([] (make-loop nil))
  ([writer]
   (->HitsLoop (adapters/make-default-reader)
               (adapters/make-default-weights)
               writer)))

(m/=> lookup-hub [:=> [:cat :any] number?])
(m/=> lookup-auth [:=> [:cat :any] number?])
(m/=> top-hubs [:=> [:cat nat-int?] s/Ranked])
(m/=> top-authorities [:=> [:cat nat-int?] s/Ranked])
(m/=> make-loop [:function [:=> [:cat] s/SynthLoop] [:=> [:cat :any] s/SynthLoop]])
