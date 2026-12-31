(ns hive-knowledge.vector.persistent-store-test
  "Facets for hive-knowledge.vector.persistent-store: the IVectorIndex law
   suite over a real PersistentProximumIndex on the :memory backend (a fresh
   store id per instance, never the file backend), and a golden over the
   lifecycle answers.

   Pinned current behaviour (card filed): delete-vec! answers
   {:deleted true} for an id that was never inserted and still decrements
   :count, so the tally can go below zero."
  (:require [clojure.test :refer [deftest is]]
            [hive-knowledge.vector.persistent-store :as ps]
            [hive-knowledge.vector.protocol :as proto]
            [hive-knowledge.vector.schema :as vs]
            [hive-schemas.port :refer [deftest-port-contract]]
            [hive-test.golden :refer [deftest-golden]]))

(defn- memory-index
  "An initialized 3-dim index on the :memory backend. The store id derives
   from :path, so a unique path gives each instance its own store."
  []
  (doto (ps/create-persistent-store)
    (proto/init-index! {:dim 3 :capacity 1000 :backend :memory
                        :path (str "covk13-mem-" (random-uuid))})))

(def ^:private Vec3 [:vector {:min 3 :max 3} [:double {:min -1.0 :max 1.0}]])
(def ^:private Id [:string {:min 1 :max 8}])

(deftest-port-contract persistent-index-laws
  {:port/methods
   {proto/insert!        {:in [:cat Id Vec3] :out vs/InsertResult}
    proto/delete-vec!    {:in [:cat Id] :out vs/DeleteResult}
    proto/search-nearest {:in  [:cat Vec3 [:int {:min 1 :max 10}]]
                          :out [:vector vs/DistanceHit]
                          ;; at most k hits, nearest first
                          :rel (fn [[_ k] out]
                                 (and (<= (count out) k)
                                      (= (map :distance out) (sort (map :distance out)))))}
    proto/flush-index!   {:in [:cat] :out vs/FlushResult}
    proto/index-stats    {:in  [:cat] :out vs/IndexBackendStats
                          :rel (fn [_ out] (and (:initialized? out) (= 3 (:dim out))
                                                (= :memory (:backend out))))}}}
  (memory-index))

(deftest-golden lifecycle-golden
  "test/golden/vector/persistent-store-lifecycle.edn"
  ;; steps run in a let: a map literal past 8 entries evaluates in hash order
  (let [fresh            (ps/create-persistent-store)
        idx              (memory-index)
        fresh-stats      (proto/index-stats fresh)
        fresh-insert     (proto/insert! fresh "a" [1.0 0.0 0.0])
        fresh-search     (proto/search-nearest fresh [1.0 0.0 0.0] 1)
        fresh-flush      (proto/flush-index! fresh)
        insert-a         (proto/insert! idx "a" [1.0 0.0 0.0])
        insert-b         (proto/insert! idx "b" [0.0 1.0 0.0])
        insert-dup       (proto/insert! idx "a" [1.0 0.0 0.0])
        insert-wrong-dim (proto/insert! idx "c" [1.0 0.0])
        search           (proto/search-nearest idx [1.0 0.0 0.0] 2)
        delete-a         (proto/delete-vec! idx "a")
        stats-after-a    (proto/index-stats idx)
        ;; BUG pinned: an absent id still answers :deleted true and decrements
        delete-absent    (proto/delete-vec! idx "never-inserted")
        stats-after-abs  (proto/index-stats idx)
        flush            (proto/flush-index! idx)]
    {:fresh-stats fresh-stats :fresh-insert fresh-insert :fresh-search fresh-search
     :fresh-flush fresh-flush :insert-a insert-a :insert-b insert-b :insert-dup insert-dup
     :insert-wrong-dim insert-wrong-dim :search search :delete-a delete-a
     :count-after-delete (:count stats-after-a) :delete-absent delete-absent
     :count-after-absent (:count stats-after-abs) :stats stats-after-abs :flush flush}))

(deftest create-persistent-store-is-uninitialized-test
  (let [s (ps/create-persistent-store)]
    (is (satisfies? proto/IVectorIndex s))
    (is (false? (:initialized? (proto/index-stats s))))))
