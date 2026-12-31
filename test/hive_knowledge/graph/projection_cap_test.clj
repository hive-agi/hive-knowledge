;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.projection-cap-test
  "add-projection-edges-batch! caps the :projects-to edges of every synthetic
   at the writer [NATIVE-RSS-0.4]. A trifecta pins the pure cap predicate;
   the store tests pin that a batch past the cap is truncated, that existing
   projections count toward it, and that an already-projected target is not
   written twice."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-knowledge.graph.synthetic :as synth]
            [hive-mcp.knowledge-graph.store.fixtures :as fixtures]
            [hive-schemas.test :as hst]))

(use-fixtures :once (fn [f] (synth/register-schema!) (f)))
(use-fixtures :each fixtures/datascript-fixture)

(hst/deftrifecta-from-schema under-projection-cap-contract
  hive-knowledge.graph.synthetic/under-projection-cap?
  {:in [:cat [:int {:min 0 :max 30}] [:int {:min 0 :max 30}]]
   :out :boolean
   :rel (fn [[n cap] out] (= out (< n cap)))
   :classify (fn [_ out] out)
   :classify-domain #{true false}
   :num-tests 200})

(defn- entries [n] (mapv #(str "entry-" %) (range n)))

(defn- new-synth []
  (synth/create-synthetic! {:type :semantic-cluster :members #{"m-a" "m-b"}}))

(deftest batch-past-the-cap-is-truncated
  (let [sid (new-synth)
        ids (synth/add-projection-edges-batch! sid (entries 40) {:max-projections 10})]
    (is (= 10 (count ids)))
    (is (= 10 (count (synth/get-projections sid))))
    (testing "the first max-projections targets win, in order"
      (is (= (set (take 10 (entries 40))) (set (synth/get-projections sid)))))))

(deftest existing-projections-count-toward-the-cap
  (let [sid (new-synth)]
    (synth/add-projection-edge! sid "pre-0")
    (synth/add-projection-edge! sid "pre-1")
    (synth/add-projection-edge! sid "pre-2")
    (is (= 2 (count (synth/add-projection-edges-batch! sid (entries 10) {:max-projections 5}))))
    (is (= 5 (count (synth/get-projections sid))))
    (testing "a synthetic at the cap takes no new edge"
      (is (= [] (synth/add-projection-edges-batch! sid ["late"] {:max-projections 5})))
      (is (= 5 (count (synth/get-projection-edges sid)))))))

(deftest already-projected-target-is-not-rewritten
  (let [sid (new-synth)]
    (synth/add-projection-edges-batch! sid ["a" "b"])
    (is (= 1 (count (synth/add-projection-edges-batch! sid ["a" "b" "b" "c"]))))
    (is (= 3 (count (synth/get-projection-edges sid))))))

(deftest default-cap-matches-blob-threshold
  (let [sid (new-synth)]
    (is (= synth/default-blob-threshold synth/default-max-projections))
    (is (= 15 (count (synth/add-projection-edges-batch! sid (entries 20)))))
    (is (= 8 (count (synth/add-projection-edges-batch! (new-synth) (entries 8)))))))
