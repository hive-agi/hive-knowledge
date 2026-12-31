;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.skipgram-pairs
  "Pure, seed-reproducible training pairs for a future skipgram trainer.
   The sampler is deliberately separate from the PPMI/SVD baseline."
  (:require [malli.core :as m]))

(defn sample-pairs
  "Turn a corpus of walks into {:positive [[focus context] ...]
   :negative [[focus sampled-context] ...]}. Negatives never include the
   focus or a context observed as positive for that focus in the corpus.
   Draw with replacement from a stable, sorted vocabulary. If no eligible
   negatives exist, that positive produces none. k is negatives per positive."
  [corpus window k seed]
  (when-not (and (integer? window) (pos? window)
                 (integer? k) (<= 0 k))
    (throw (ex-info "window must be positive and k nonnegative" {:window window :k k})))
  (let [walks (mapv vec corpus)
        vocabulary (vec (sort-by pr-str (set (mapcat identity walks))))
        positive (vec (mapcat (fn [walk]
                                (for [i (range (count walk))
                                      j (range (max 0 (- i window))
                                               (min (count walk) (+ i window 1)))
                                      :when (not= i j)]
                                  [(nth walk i) (nth walk j)]))
                              walks))
        forbidden (reduce (fn [acc [focus context]]
                            (update acc focus (fnil conj #{}) context))
                          {} positive)
        pools (into {} (for [focus (set (map first positive))]
                         [focus (vec (remove #(or (= focus %)
                                                  (contains? (get forbidden focus) %))
                                             vocabulary))]))
        rng (java.util.Random. (long seed))]
    {:positive positive
     :negative (vec (mapcat (fn [[focus _]]
                             (let [pool (get pools focus)]
                               (when (seq pool)
                                 (repeatedly k #(vector focus (nth pool (.nextInt rng (count pool))))))))
                           positive))}))

(m/=> sample-pairs [:=> [:cat [:sequential [:sequential :any]] pos-int? nat-int? :int]
                     [:map [:positive [:vector [:vector {:min 2 :max 2} :any]]]
                           [:negative [:vector [:vector {:min 2 :max 2} :any]]]]])
