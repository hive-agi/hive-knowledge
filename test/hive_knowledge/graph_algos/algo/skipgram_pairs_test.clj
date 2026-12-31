;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.skipgram-pairs-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-knowledge.graph-algos.algo.skipgram-pairs :as pairs]))

(defn sampling-contract
  [{:keys [corpus window k seed]}]
  (let [{:keys [positive negative]} (pairs/sample-pairs corpus window k seed)
        forbidden (reduce (fn [acc [focus context]]
                            (update acc focus (fnil conj #{}) context))
                          {} positive)]
    {:positive positive
     :negative negative
     :valid? (and (every? (fn [[focus context]]
                            (and (not= focus context)
                                 (not (contains? (get forbidden focus) context))))
                          negative)
                  (<= (count negative) (* k (count positive))))}))

(deftrifecta seeded-skipgram-pairs
  hive-knowledge.graph-algos.algo.skipgram-pairs-test/sampling-contract
  {:cases {:open {:corpus [["a" "b"] ["c" "d"]] :window 1 :k 2 :seed 17}
           :closed {:corpus [["a" "b"]] :window 1 :k 3 :seed 17}
           :empty {:corpus [] :window 1 :k 2 :seed 17}}
   :gen (gen/fmap (fn [seed] {:corpus [["a" "b"] ["c" "d"]]
                              :window 1 :k 3 :seed seed}) gen/int)
   :pred (fn [out] (and (:valid? out) (vector? (:positive out))
                        (vector? (:negative out))))
   :num-tests 50
   :mutations [["allows-self" (fn [_] {:positive [] :negative [["a" "a"]] :valid? false})]
               ["drops-output" (fn [_] {:positive nil :negative nil :valid? false})]]
   :assert (fn []
             (let [args {:corpus [["a" "b"] ["c" "d"]]
                         :window 1 :k 2 :seed 17}
                   first-run (sampling-contract args)
                   again (sampling-contract args)]
               (is (= first-run again) "same seed yields identical pairs")
               (is (= 4 (count (:positive first-run))))
               (is (= 8 (count (:negative first-run))))
               (is (:valid? first-run))
               (is (= [] (:negative (sampling-contract
                                    {:corpus [["a" "b"]] :window 1 :k 3 :seed 17}))))))})

(deftest invalid-options-are-rejected
  (testing "Unbounded and negative sampling options are rejected before allocation"
    (is (thrown? clojure.lang.ExceptionInfo (pairs/sample-pairs [["a"]] 0 1 1)))
    (is (thrown? clojure.lang.ExceptionInfo (pairs/sample-pairs [["a"]] 1 -1 1)))))
