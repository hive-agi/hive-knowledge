(ns hive-knowledge.memory.relevance-floor-test
  "Calibrated relevance floors: the pure resolution rules, the filter, the
   unrelated-query behaviour and the caller-limit invariant."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-knowledge.memory.relevance-floor :as floor]
            [hive-test.trifecta :refer [deftrifecta]]))

(def table
  {["nomic-embed-text" "qdrant" "title+content"] 0.50
   ["nomic-embed-text" "qdrant"]                  0.55
   ["nomic-embed-text"]                           0.60})

;; ---------------------------------------------------------------------------
;; Resolution: golden + property for the one-argument subject
;; ---------------------------------------------------------------------------

(deftrifecta resolve-floor-rules
  hive-knowledge.memory.relevance-floor/resolve-floor
  {:cases {{:table table
            :profile {:model "nomic-embed-text" :backend "qdrant"
                      :serializer "title+content"}}
           0.50

           {:table table
            :profile {:model "nomic-embed-text" :backend "qdrant"
                      :serializer "raw"}}
           0.55

           {:table table
            :profile {:model "nomic-embed-text" :backend "milvus"}}
           0.55

           {:table table :profile {:model "nomic-embed-text"}}
           0.60

           {:table table :profile {:model "unmeasured-model"}}
           nil

           {:table table :profile {:model "nomic-embed-text"} :override 0.3}
           0.3

           {:table table :profile {:model "nomic-embed-text"} :override "0.4"}
           0.4

           {:table table :profile {:model "nomic-embed-text"} :override -1}
           0.60

           {:table {} :profile {}}
           nil}
   :xf    identity
   :gen   (gen/hash-map :table (gen/return table)
                        :profile (gen/hash-map :model (gen/elements ["nomic-embed-text" "other"])))
   :pred  #(or (nil? %) (floor/valid-floor? %))
   :num-tests 50})

(defspec override-always-wins 100
  (prop/for-all [o (gen/double* {:min 0.0 :max 2.0 :NaN? false :infinite? false})]
    (= (double o)
       (floor/resolve-floor {:table table
                             :profile {:model "nomic-embed-text"}
                             :override o}))))

;; ---------------------------------------------------------------------------
;; Filter
;; ---------------------------------------------------------------------------

(defn- hit [id d] {:id id :distance d})

(deftest apply-floor-drops-only-weak-hits
  (let [hits [(hit "a" 0.2) (hit "b" 0.55) (hit "c" 0.56) (hit "d" 0.9)]
        {:keys [kept dropped floor]} (floor/apply-floor 0.55 hits)]
    (is (= ["a" "b"] (mapv :id kept)) "order kept, boundary inclusive")
    (is (= ["c" "d"] (mapv :id dropped)))
    (is (= 0.55 floor))))

(deftest nil-floor-keeps-everything
  (let [hits [(hit "a" 0.2) (hit "d" 0.99)]]
    (is (= hits (:kept (floor/apply-floor nil hits))))))

(deftest hit-without-numeric-distance-is-never-dropped
  (let [hits [{:id "x"} {:id "y" :distance nil} (hit "z" 0.9)]]
    (is (= ["x" "y"] (mapv :id (:kept (floor/apply-floor 0.5 hits)))))))

(defspec floor-partitions-the-input 100
  (prop/for-all [ds (gen/vector (gen/double* {:min 0.0 :max 1.5 :NaN? false :infinite? false}))
                 f  (gen/double* {:min 0.0 :max 1.5 :NaN? false :infinite? false})]
    (let [hits (map-indexed (fn [i d] (hit (str i) d)) ds)
          {:keys [kept dropped]} (floor/apply-floor f hits)]
      (and (= (count hits) (+ (count kept) (count dropped)))
           (every? #(<= (:distance %) f) kept)
           (every? #(> (:distance %) f) dropped)))))

;; ---------------------------------------------------------------------------
;; Boundary: unrelated query, limit, uncalibrated profile
;; ---------------------------------------------------------------------------

(def profile {:model "nomic-embed-text" :backend "qdrant"})

(deftest unrelated-query-returns-fewer-than-the-limit
  (testing "a nonsense query fills k with distant neighbours; the floor empties it"
    (let [nonsense (mapv #(hit (str "n" %) (+ 0.7 (* 0.01 %))) (range 10))
          out (floor/floor-vanilla {:limit 10} nonsense
                                   {:table table :profile profile})]
      (is (= [] (:kept out)))
      (is (= 10 (count (:dropped out))))
      (is (= 0.55 (:floor out))))))

(deftest related-query-keeps-close-hits-and-the-caller-limit-is-not-padded
  (let [hits (into [(hit "r1" 0.3) (hit "r2" 0.4)]
                   (map #(hit (str "w" %) 0.8) (range 8)))
        out (floor/floor-vanilla {:limit 10} hits {:table table :profile profile})]
    (is (= ["r1" "r2"] (mapv :id (:kept out))))
    (is (<= (count (:kept out)) 10))))

(deftest uncalibrated-profile-keeps-every-hit
  (let [hits (mapv #(hit (str %) 0.95) (range 5))
        out (floor/floor-vanilla {} hits {:table table
                                          :profile {:model "unmeasured"}})]
    (is (nil? (:floor out)))
    (is (= 5 (count (:kept out))))))

(deftest per-call-max-distance-overrides-the-table
  (let [hits [(hit "a" 0.3) (hit "b" 0.5)]]
    (is (= ["a"] (mapv :id (:kept (floor/floor-vanilla {:max_distance 0.4} hits
                                                       {:table table :profile profile})))))
    (is (= ["a"] (mapv :id (:kept (floor/floor-vanilla {"max_distance" "0.4"} hits
                                                       {:table table :profile profile})))))
    (is (= ["a" "b"] (mapv :id (:kept (floor/floor-vanilla {:max_distance "junk"} hits
                                                           {:table {} :profile {}})))))))

(deftest config-readers-tolerate-absent-or-malformed-config
  (is (= {} (floor/config-table (constantly nil))))
  (is (= {} (floor/config-table (constantly "nope"))))
  (is (= table (floor/config-table (constantly table))))
  (is (= {} (floor/config-profile (constantly nil))))
  (is (= {:model "m" :backend "b"}
         (floor/config-profile (constantly {:model "m" :backend "b"})))))
