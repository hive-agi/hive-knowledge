;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.snapshot-test
  "The flat-array edge snapshot: schema, arc rules, the id dictionary both
   ways and symmetric rows, on hand-picked and generated arc seqs."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.graph-algos.schema :as gs]
            [hive-knowledge.graph-algos.snapshot :as snap]
            [hive-schemas.test :as hst]
            [malli.core :as m]))

(def ^:private wf
  (let [w {:refines 1.0 :depends-on 0.8 :neg -1.0}]
    (fn [rel] (get w rel 0.3))))

(hst/deftrifecta-from-schema build-law
  hive-knowledge.graph-algos.snapshot/build
  {:in  [:cat gs/Arcs gs/WeightFn]
   :out gs/EdgeSnapshot
   ;; n = distinct endpoints of positive-weight arcs (self-loops included);
   ;; rows hold 2 entries per non-loop kept arc; degrees sum to 2m.
   :rel (fn [[arcs wf] out]
          (let [w     (fn [{:keys [relation confidence]}]
                        (* (double (or (wf relation) 0.0)) (double (or confidence 1.0))))
                kept  (filter (comp pos? w) arcs)
                nodes (into #{} (mapcat (juxt :from :to)) kept)
                loops (count (filter #(= (:from %) (:to %)) kept))]
            (and (= (count nodes) (:n out))
                 (= (* 2 (- (count kept) loops)) (alength ^ints (:targets out)))
                 (< (Math/abs (- (* 2.0 (:m out))
                                 (reduce + 0.0 (seq ^doubles (:degree out)))))
                    1e-9))))
   :num-tests 50})

(deftest arc-rules
  (let [s (snap/build [{:from "b" :to "a" :relation :refines :confidence 0.5}
                       {:from "a" :to "b" :relation :depends-on}
                       {:from "c" :to "c" :relation :refines}
                       {:from "a" :to "d" :relation :neg}
                       {:from "a" :to "e" :relation :refines :confidence 0.0}]
                      wf)]
    (is (m/validate gs/EdgeSnapshot s))
    (testing "ids sorted, dictionary both ways; dropped arcs add no node"
      (is (= ["a" "b" "c"] (vec (:ids s))))
      (is (= "b" (snap/node-id s 1)))
      (is (= 2 (snap/dense-id s "c")))
      (is (nil? (snap/dense-id s "d"))))
    (testing "symmetric rows, duplicate arcs kept as separate entries"
      (is (= [0 2 4 4] (vec (:offsets s))))
      (is (= [1 1 0 0] (vec (:targets s))))
      (is (= [0.5 0.8 0.5 0.8] (vec (:weights s)))))
    (testing "self-loop: 2w on the diagonal and degree, w in m"
      (is (= [0.0 0.0 2.0] (vec (:self-weight s))))
      (is (= [1.3 1.3 2.0] (vec (:degree s))))
      (is (== 2.3 (:m s))))
    (is (= {"a" "a" "b" "a" "c" "c"} (snap/labels->map s (int-array [0 0 2]))))
    (is (pos? (snap/arc-bytes s)))))

(deftest tie-rank-follows-str-order
  (let [s (snap/build [{:from 10 :to 9 :relation :refines} {:from 9 :to 100 :relation :refines}] wf)]
    (is (= [9 10 100] (vec (:ids s))))
    (is (= [2 0 1] (vec (:tie-rank s))) "str order: \"10\" < \"100\" < \"9\"")))

(deftest empty-snapshot
  (let [s (snap/build [] wf)]
    (is (m/validate gs/EdgeSnapshot s))
    (is (zero? (:n s)))
    (is (= [0] (vec (:offsets s))))))
