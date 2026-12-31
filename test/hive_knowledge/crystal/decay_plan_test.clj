(ns hive-knowledge.crystal.decay-plan-test
  "Pure unit tests for decay-plan: the edge-decay strategy that normalises
   host row keys, touches :co-accessed edges only, and answers
   {:op :fresh|:decay|:prune} per edge."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.crystal.hooks :as hooks]))

(defn- host-edge
  "Build a host-shaped edge as the KG answers it: keys are :kg-edge/<k>."
  [id relation confidence millis]
  {(keyword "kg-edge" "id") id
   (keyword "kg-edge" "relation") relation
   (keyword "kg-edge" "confidence") confidence
   (keyword "kg-edge" "last-verified") (java.util.Date. millis)})

(defn- bare-edge
  "A bare arc map as old test stubs pass: keys are bare keywords."
  [id relation confidence millis]
  {:id id :relation relation :confidence confidence
   :last-verified (java.util.Date. millis)})

(def ^:private far-past 0)               ; epoch 0: guaranteed stale
(def ^:private now      99999999999999)  ; far future
(def ^:private recent   (- now 1000))    ; 1 ms ago: fresh

(def ^:private defaults {:staleness-days 30})

(deftest decay-plan-filters-non-co-access
  (let [edges [(host-edge "e1" :refines 0.9 far-past)
               (host-edge "e2" :implements 0.8 far-past)
               (host-edge "e3" :depends-on 0.7 far-past)
               (host-edge "e4" :co-accessed 0.7 far-past)]
        plan (hooks/decay-plan edges now defaults)]
    (is (= 1 (count plan)) "only :co-accessed edges enter the plan (D2)")
    (is (= "e4" (:id (first plan))))))

(deftest decay-plan-prunes-below-threshold
  (let [edges [(host-edge "e1" :co-accessed 0.12 far-past)]
        plan (hooks/decay-plan edges now defaults)
        entry (first plan)]
    (is (= :prune (:op entry))
        "co-accessed edge at 0.12 - 0.05 = 0.07 < 0.1 prune-threshold is pruned")
    (is (= "e1" (:id entry)))))

(deftest decay-plan-decays-stale-co-access
  (let [edges [(host-edge "e1" :co-accessed 0.5 far-past)]
        plan (hooks/decay-plan edges now defaults)
        entry (first plan)]
    (is (= :decay (:op entry))
        "stale co-accessed edge above prune-threshold decays")
    (is (= "e1" (:id entry)))
    (is (< (Math/abs (- 0.45 (:confidence entry))) 1e-9)
        "0.5 - 0.05 = 0.45")))

(deftest decay-plan-fresh-edge-is-fresh
  (let [edges [(host-edge "e1" :co-accessed 0.9 recent)]
        plan (hooks/decay-plan edges now defaults)
        entry (first plan)]
    (is (= :fresh (:op entry))
        "recently-verified co-accessed edge is fresh")
    (is (= "e1" (:id entry)))))

(deftest decay-plan-handles-bare-keys
  (let [edges [(bare-edge "e1" :co-accessed 0.5 far-past)
               (bare-edge "e2" :co-accessed 0.9 recent)]
        plan (hooks/decay-plan edges now defaults)]
    (is (= 2 (count plan)))
    (is (= :decay (:op (first plan))) "bare stale edge decays")
    (is (= :fresh (:op (second plan))) "bare fresh edge is fresh")))

(deftest decay-plan-orders-by-oldest-first
  (let [edges [(host-edge "e1" :co-accessed 0.5 recent)
               (host-edge "e2" :co-accessed 0.5 far-past)
               (host-edge "e3" :co-accessed 0.5 (- now (* 2 24 60 60 1000)))]
        plan (hooks/decay-plan edges now defaults)]
    (is (= "e2" (:id (nth plan 0))) "oldest (epoch 0) is first")
    (is (= "e3" (:id (nth plan 1))) "second oldest (2 days ago)")))

(deftest decay-plan-respects-limit
  (let [edges [(host-edge "e1" :co-accessed 0.5 far-past)
               (host-edge "e2" :co-accessed 0.5 far-past)
               (host-edge "e3" :co-accessed 0.5 far-past)]
        plan (hooks/decay-plan edges now {:staleness-days 30 :limit 2})]
    (is (= 2 (count plan)) "limit caps the plan to 2")))

(deftest decay-plan-edge-without-last-verified-is-stale
  (let [edge {:id "e1" :relation :co-accessed :confidence 0.5}
        plan (hooks/decay-plan [edge] now defaults)]
    (is (= :decay (:op (first plan)))
        "edge without last-verified (ts=0) is treated as stale: now-0 > staleness")))

(deftest decay-plan-edge-with-recent-last-verified-is-fresh
  (let [edge {:kg-edge/id "e1" :kg-edge/relation :co-accessed
              :kg-edge/confidence 0.5
              :kg-edge/last-verified (java.util.Date. (- now 1000))}
        plan (hooks/decay-plan [edge] now defaults)]
    (is (= :fresh (:op (first plan)))
        "recently-verified host-shaped edge is fresh")))

(deftest decay-plan-semantic-edge-not-in-plan
  (let [semantic-rels [:refines :implements :depends-on :supersedes
                       :contradicts :derived-from :applies-to :projects-to]
        edges (mapv (fn [r i]
                      (host-edge (str "e" i) r 0.9 far-past))
                    semantic-rels (range))
        plan (hooks/decay-plan edges now defaults)]
    (is (zero? (count plan))
        "no semantic relation enters the decay plan (D2)")))