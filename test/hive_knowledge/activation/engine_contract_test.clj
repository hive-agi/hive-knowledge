(ns hive-knowledge.activation.engine-contract-test
  "Golden over one caller's activation sequence, end to end through the
   ports only: a test resolver registered as a `resolve-ids` method (the
   open extension point), a stub IEdgeSource and a stub IEntryPreview.
   Covers pins, the frontier, cooldown and the never-twice rule."
  (:require [clojure.test :refer [use-fixtures]]
            [hive-knowledge.activation.addon :as addon]
            [hive-knowledge.activation.block :as block]
            [hive-knowledge.activation.engine :as engine]
            [hive-knowledge.activation.frontier :as frontier]
            [hive-knowledge.activation.registry :as reg]
            [hive-knowledge.activation.resolver :as resolver]
            [hive-knowledge.activation.spread :as spread]
            [hive-knowledge.activation.telemetry :as tel]
            [hive-test.golden :refer [deftest-golden]]))

(defmethod resolver/resolve-ids ::fixed
  [goal limit]
  (vec (take limit (:ids goal))))

(defrecord MapEdgeSource [m]
  spread/IEdgeSource
  (-incident [_ node-id] (get m node-id [])))

(defrecord TitlePreview []
  frontier/IEntryPreview
  (-preview [_ id] {:type "note" :title (str "Title of " id) :access-count 0}))

(defn- edge [from to rel]
  {:kg-edge/from from :kg-edge/to to :kg-edge/relation rel :kg-edge/confidence 1.0})

(def ^:private graph
  {"p1" [(edge "p1" "near1" :refines)]
   "p2" [(edge "p2" "near2" :implements)]})

(defn- clean [t]
  (reg/clear!) (engine/reset-state!) (block/reset!) (tel/reset!)
  (try (binding [spread/*edge-source* (->MapEdgeSource graph)
                 frontier/*entry-preview* (->TitlePreview)]
         (t))
       (finally (reg/clear!) (engine/reset-state!) (block/reset!) (tel/reset!))))

(use-fixtures :each clean)

(deftest-golden activation-sequence-golden
  "test/golden/activation/engine-sequence.edn"
  (do
    (reg/register-many! [{:id :code-rule
                          :when {:tool #{"code"}}
                          :then {:goal {:kind ::fixed :ids ["p1" "p2" "p3"]} :cap 2}
                          :cooldown 2}
                         {:id :never
                          :when {:tool #{"nope"}}
                          :then {:goal {:kind ::fixed :ids ["zz"]}}}])
    (let [ctx      {:tool-name "code" :cues #{} :caller-id "c1"}
          eligible (mapv :id (engine/eligible-rules {:turn 1 :fired {}} ctx))
          t1       (engine/activate ctx)
          t2       (engine/activate ctx)
          t3       (engine/activate ctx)
          other    (engine/activate {:tool-name "fs" :caller-id "c1"})
          provided (addon/provider {:tool-name "code" :caller-id "c2"})
          block    (block/emitter {:caller-id "c2"})]
      {:eligible      eligible
       :resolve-goal  (engine/resolve-goal {:kind ::fixed :ids ["a" "b"]} 1)
       :frontier-none (engine/frontier-for [] {})
       :turn-1        (update t1 :pins (comp vec sort))
       :turn-2        t2
       :turn-3        (update t3 :pins (comp vec sort))
       :non-matching  other
       :provider      (update provided :pins (comp vec sort))
       :block         block
       :offers        (:offered-ids (tel/summary (constantly nil)))})))
