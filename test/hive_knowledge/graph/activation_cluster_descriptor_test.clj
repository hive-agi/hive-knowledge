;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.activation-cluster-descriptor-test
  "Trifecta for build-cluster-descriptor: a member is a [node-id label] pair,
   and both spellings of that pair must read the same.

   group-clusters hands it MapEntries (from `group-by val` over a label map);
   the property tests and any hand-built caller hand it plain vectors. The
   descriptor once read members with `key`, which only accepts a MapEntry, so
   every vector member threw ClassCastException (kanban
   20260908193229-00a6cf2f)."
  (:require [clojure.test :refer [is]]
            [clojure.test.check.generators :as gen]
            [hive-knowledge.graph.activation :as act]
            [hive-test.trifecta :refer [deftrifecta]]))

(defn describe
  "Subject: build the descriptor for `node-ids` under label :c, with members
   spelled as `:shape` (:vector or :map-entry) and every node scored 0.5."
  [{:keys [node-ids shape]}]
  (let [amap    (zipmap node-ids (repeat 0.5))
        members (mapv (fn [nid]
                        (if (= :map-entry shape)
                          (first {nid :c})
                          [nid :c]))
                      node-ids)]
    (act/build-cluster-descriptor amap [:c members])))

(defn- faithful?
  "The descriptor names exactly the given nodes, in order, each with its score."
  [{:keys [node-ids]} desc]
  (and (= (count node-ids) (:size desc))
       (= (vec node-ids) (mapv :id (:nodes desc)))
       (every? #(= 0.5 (:score %)) (:nodes desc))))

(def gen-input
  (gen/hash-map :node-ids (gen/vector (gen/fmap #(str "n" %) gen/nat) 1 8)
                :shape    (gen/elements [:vector :map-entry])))

(deftrifecta build-cluster-descriptor-reads-any-pair
  hive-knowledge.graph.activation-cluster-descriptor-test/describe
  {:golden-path   "test/golden/graph/build-cluster-descriptor.edn"
   :cases         {:vector-members    {:node-ids ["a" "b" "c"] :shape :vector}
                   :map-entry-members {:node-ids ["a" "b" "c"] :shape :map-entry}
                   :single            {:node-ids ["solo"] :shape :vector}}
   :gen           gen-input
   :pred          (fn [desc] (and (map? desc) (= :c (:cluster-id desc))
                                  (= (:size desc) (count (:nodes desc)))))
   :num-tests     100
   :mutations     [["drops-a-node" (fn [{:keys [node-ids]}]
                                     {:cluster-id :c
                                      :nodes (mapv (fn [n] {:id n :score 0.5}) (rest node-ids))
                                      :size (dec (count node-ids))})]
                   ["zero-scores"  (fn [{:keys [node-ids]}]
                                     {:cluster-id :c
                                      :nodes (mapv (fn [n] {:id n :score 0.0}) node-ids)
                                      :size (count node-ids)})]]
   :assert        (fn []
                    (doseq [shape [:vector :map-entry]]
                      (let [in {:node-ids ["a" "b" "c"] :shape shape}]
                        (is (faithful? in (describe in))
                            (str shape " members produce the same descriptor")))))})
