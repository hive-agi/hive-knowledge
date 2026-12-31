(ns hive-knowledge.crystal.lifecycle-budget-test
  "Bounded, resumable lifecycle cycles (:ch/a promotion backfill, :ch/b
   decay). The pure stratum is tested on values; the cycles run against a
   recording ILifecycleIndex bound through `li/*lifecycle-index*`, so each
   test asserts what was READ (pages, never a scan) and WRITTEN."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-knowledge.crystal.hooks :as hooks]
            [hive-knowledge.crystal.lifecycle-budget :as lb]
            [hive-knowledge.graph.lifecycle-index :as li]))

(use-fixtures :each (fn [t] (reset! @#'hooks/walk-state {}) (t) (reset! @#'hooks/walk-state {})))

(def ^:private day (* 24 60 60 1000))
(def ^:private now (System/currentTimeMillis))

(defn- row [eid id rel conf age-days & {:keys [scope from to] :or {scope "p"}}]
  {:db/eid eid :kg-edge/id id :kg-edge/relation rel :kg-edge/confidence conf
   :kg-edge/scope scope :kg-edge/from (or from (str id "-a")) :kg-edge/to (or to (str id "-b"))
   :kg-edge/last-verified (java.util.Date. (long (- now (* age-days day))))})

;; =============================================================================
;; Recording port
;; =============================================================================

(defrecord RecordingIndex [rows calls writes]
  li/ILifecycleIndex
  (-rows-after [_ cursor limit]
    (swap! calls conj [:rows-after cursor limit])
    (->> (vals @rows)
         (sort-by lb/row-cursor)
         (filter #(let [[ms e] (lb/row-cursor %)] (li/after-cursor? cursor ms e)))
         (take limit)
         vec))
  (-row-count [_] (swap! calls conj [:row-count]) (count @rows))
  (-update-confidence! [_ id c]
    (swap! writes conj [:confidence id c])
    (swap! rows (fn [m] (reduce-kv (fn [acc k r] (assoc acc k (cond-> r (= id (:kg-edge/id r)) (assoc :kg-edge/confidence c)))) {} m))))
  (-remove-edge! [_ id]
    (swap! writes conj [:remove id])
    (swap! rows (fn [m] (into {} (remove #(= id (:kg-edge/id (val %)))) m))))
  (-edge-exists? [_ from to rel]
    (boolean (some #(and (= from (:kg-edge/from %)) (= to (:kg-edge/to %)) (= rel (:kg-edge/relation %)))
                   (vals @rows))))
  (-add-edge! [_ edge] (swap! writes conj [:add (select-keys edge [:from :to :relation :scope])]) "new"))

(defn- recording [rows]
  (->RecordingIndex (atom (into {} (map (juxt :db/eid identity)) rows)) (atom []) (atom [])))

(defn- page-reads [idx] (filter #(= :rows-after (first %)) @(:calls idx)))

;; =============================================================================
;; Pure stratum
;; =============================================================================

(deftest normalize-keeps-positive-ints-only
  (is (= lb/defaults (lb/normalize nil)))
  (is (= (assoc lb/defaults :page-size 7) (lb/normalize {:page-size 7 :max-ms -1 :max-rows "x"}))))

(deftest read-config-reads-the-budget-path
  (let [asked (atom nil)]
    (is (= 9 (:decay-limit (lb/read-config (fn [p] (reset! asked p) {:decay-limit 9})))))
    (is (= [:kg-lifecycle :budget] @asked)))
  (is (= lb/defaults (lb/read-config (fn [_] (throw (ex-info "boom" {}))))))
  (is (= lb/defaults (lb/read-config nil))))

(deftest decay-candidates-stop-at-the-first-fresh-row
  (let [rows [(row 1 "a" :co-accessed 0.5 90) (row 2 "b" :refines 0.5 80)
              (row 3 "c" :co-accessed 0.5 70 :scope "q") (row 4 "d" :co-accessed 0.5 1)
              (row 5 "e" :co-accessed 0.5 99)]
        out  (lb/decay-candidates rows (lb/stale-cutoff now 30) "p")]
    (is (= ["a"] (mapv :kg-edge/id (:rows out))) "co-accessed, in scope, stale")
    (is (= ["a" "b" "c"] (mapv :kg-edge/id (:consumed out))))
    (is (true? (:fresh-reached? out)))))

(deftest take-until-writes-keeps-the-cursor-before-the-next-write
  (let [rows (mapv #(hash-map :n %) (range 10))]
    (is (= [0 1 2 3 4] (mapv :n (lb/take-until-writes rows #(even? (:n %)) 3))))
    (is (= 10 (count (lb/take-until-writes rows #(even? (:n %)) 99))))
    (is (= [] (lb/take-until-writes rows (constantly true) 0)))))

(deftest progress-reports-remaining-of-the-pass
  (is (= {:scanned 10 :remaining 90 :done? false :cursor [5 6]}
         (lb/progress {:scanned 10 :pass-scanned 10 :pass-total 100 :done? false :cursor [5 6]})))
  (is (= {:scanned 3 :remaining 0 :done? true :cursor nil}
         (lb/progress {:scanned 3 :pass-scanned 103 :pass-total 100 :done? true :cursor [5 6]})))
  (is (nil? (:remaining (lb/progress {:scanned 1 :pass-scanned 1 :pass-total nil :done? false :cursor nil})))))

(deftest walk-pages-honours-every-bound
  (let [rows  (mapv #(hash-map :db/eid % :kg-edge/last-verified (java.util.Date. (long %))) (range 1 101))
        read  (fn [c n] (vec (take n (filter #(let [[ms e] (lb/row-cursor %)] (li/after-cursor? c ms e)) rows))))
        base  {:read-page read :clock (constantly 0) :page-size 10 :max-rows 1000 :max-ms 1000 :cursor nil :acc 0}
        all   (fn [acc rs] {:acc (+ acc (count rs)) :consumed rs})]
    (testing "the whole index, then :end?"
      (is (= {:acc 100 :cursor [100 100] :scanned 100 :end? true} (lb/walk-pages base all))))
    (testing "max-rows stops mid-pass with a cursor"
      (is (= {:acc 25 :cursor [25 25] :scanned 25 :end? false}
             (lb/walk-pages (assoc base :max-rows 25) all))))
    (testing "the clock stops it after one page"
      (let [t (atom 0)]
        (is (= 10 (:scanned (lb/walk-pages (assoc base :clock #(swap! t + 1000)) all))))))
    (testing "resumes after a cursor"
      (is (= 10 (:acc (lb/walk-pages (assoc base :cursor [90 90]) all)))))))

;; =============================================================================
;; Decay against the recording port
;; =============================================================================

(def ^:private stale-graph
  (into [(row 1 "s1" :implements 0.5 400)
         (row 2 "s2" :co-accessed 0.12 300)
         (row 3 "q1" :co-accessed 0.5 200 :scope "q")]
        (concat (map #(row (+ 10 %) (str "c" %) :co-accessed 0.5 (- 100 %)) (range 20))
                [(row 99 "fresh" :co-accessed 0.9 1)])))

(deftest decay-is-bounded-and-resumes-across-calls
  (let [idx (recording stale-graph)]
    (binding [li/*lifecycle-index* idx]
      (let [r1 (hooks/process-decay {:scope "p" :limit 5 :page-size 4})]
        (is (= {:decayed 4 :pruned 1 :fresh 0 :errors 0 :evaluated 5} (select-keys r1 [:decayed :pruned :fresh :errors :evaluated])))
        (is (false? (:done? r1)))
        (is (some? (:cursor r1)))
        (is (= (- (count stale-graph) (:scanned r1)) (:remaining r1))))
      (let [r2 (hooks/process-decay {:scope "p" :limit 100 :page-size 4})]
        (is (= 16 (:decayed r2)) "the rest of the stale co-access rows, none twice")
        (is (= 1 (:fresh r2)) "the walk reached the fresh rows")
        (is (true? (:done? r2)))
        (is (= 0 (:remaining r2)))))
    (let [writes @(:writes idx)]
      (is (= 21 (count writes)))
      (is (= 21 (count (distinct (map second writes)))) "each stale edge written once")
      (is (not-any? #{"s1" "q1" "fresh"} (map second writes)) "semantic, other-scope and fresh edges untouched")
      (is (some #{[:remove "s2"]} writes)))
    (is (every? #(<= (nth % 2) 4) (page-reads idx)) "every read is one bounded page")))

(deftest decay-never-reads-past-the-first-fresh-row
  (let [rows (into [(row 1 "old" :co-accessed 0.5 90)]
                   (map #(row (+ 10 %) (str "f" %) :co-accessed 0.5 1)) (range 1000))
        idx  (recording rows)]
    (binding [li/*lifecycle-index* idx]
      (let [r (hooks/process-decay {:page-size 10})]
        (is (= 1 (:decayed r)))
        (is (true? (:done? r)))
        (is (<= (:scanned r) 1))))
    (is (= 1 (count (page-reads idx))) "one page answered the call")))

(deftest decay-row-cap-bounds-a-call-without-losing-place
  (let [rows (map #(row % (str "o" %) :refines 0.5 (- 500 (/ % 10.0))) (range 1 301))
        idx  (recording rows)]
    (binding [li/*lifecycle-index* idx]
      (let [r1 (hooks/process-decay {:page-size 50 :max-rows 100})
            r2 (hooks/process-decay {:page-size 50 :max-rows 100})
            r3 (hooks/process-decay {:page-size 50 :max-rows 100})
            r4 (hooks/process-decay {:page-size 50 :max-rows 100})]
        (is (= [100 100 100] (mapv :scanned [r1 r2 r3])))
        (is (= [200 100] (mapv :remaining [r1 r2])))
        (is (true? (:done? r4)))
        (is (= 0 (:evaluated r4)) "no co-access rows: nothing written")))))

;; =============================================================================
;; Promotion backfill against the recording port
;; =============================================================================

(def ^:private promo-graph
  [(row 1 "weak" :co-accessed 0.3 50 :from "a" :to "b")
   (row 2 "strong" :co-accessed 0.8 40 :from "b" :to "c")
   (row 3 "linked" :co-accessed 0.9 30 :from "c" :to "d")
   (row 4 "dep" :depends-on 0.5 20 :from "d" :to "c")
   (row 5 "other" :co-accessed 0.9 10 :from "e" :to "f" :scope "q")
   (row 6 "strong2" :co-accessed 0.7 5 :from "g" :to "h")])

(deftest promotion-backfill-promotes-skips-and-counts-below
  (let [idx (recording promo-graph)]
    (binding [li/*lifecycle-index* idx]
      (let [r (hooks/process-promotions {:scope "p"})]
        (is (= {:promoted 2 :skipped 1 :below 1 :errors 0 :evaluated 3}
               (select-keys r [:promoted :skipped :below :errors :evaluated])))
        (is (true? (:done? r)))))
    (is (= #{[:add {:from "b" :to "c" :relation :depends-on :scope "p"}]
             [:add {:from "g" :to "h" :relation :depends-on :scope "p"}]}
           (set @(:writes idx))))))

(deftest promotion-limit-bounds-a-call-and-the-next-resumes
  (let [idx (recording promo-graph)]
    (binding [li/*lifecycle-index* idx]
      (let [r1 (hooks/process-promotions {:scope "p" :limit 1})
            r2 (hooks/process-promotions {:scope "p" :limit 1})
            r3 (hooks/process-promotions {:scope "p" :limit 1})]
        (is (= [1 1 1] (mapv :evaluated [r1 r2 r3])))
        (is (= [:promoted :skipped :promoted]
               (mapv #(some (fn [k] (when (pos? (k %)) k)) [:promoted :skipped]) [r1 r2 r3])))
        (is (false? (:done? r1)))))))

(deftest a-zero-limit-reads-nothing
  (let [idx (recording promo-graph)]
    (binding [li/*lifecycle-index* idx]
      (is (= 0 (:evaluated (hooks/process-promotions {:limit 0}))))
      (is (= 0 (:evaluated (hooks/process-decay {:limit 0})))))
    (is (empty? @(:calls idx)))))
