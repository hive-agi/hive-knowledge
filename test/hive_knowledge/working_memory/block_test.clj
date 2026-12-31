(ns hive-knowledge.working-memory.block-test
  "The ---WORKSPACE--- emitter: bounded body, no store query for an idle
   subscriber, nil for an unsubscribed caller, and a cursor that advances
   only over emitted entries."
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-knowledge.working-memory.block :as block]
            [hive-spi.working-memory.ports :as ports]
            [hive-spi.working-memory.reference-store :as ref]
            [hive-spi.working-memory.registry :as wm-registry]))

(def ws "20261206145338-62fa303d")

(use-fixtures :each (fn [t] (block/reset!) (wm-registry/reset-registry!) (t)
                      (block/reset!) (wm-registry/reset-registry!)))

(defn counting
  "STORE wrapped so every delta-since bumps CALLS."
  [store calls]
  (reify ports/IWorkingMemoryStore
    (get-entry [_ w k] (ports/get-entry store w k))
    (put-cas! [_ e r] (ports/put-cas! store e r))
    (watch! [_ w k f] (ports/watch! store w k f))
    (delta-since [_ w c o] (swap! calls inc) (ports/delta-since store w c o))))

(defn write!
  "A write as the verbs make it: put, then note it for the block."
  [store agent k claim]
  (let [r (ports/put-cas! store {:workspace-id ws :key k :claim claim
                                 :owner {:agent agent} :status :working} nil)]
    (block/note-write! agent (:entry r))
    (:entry r)))

(deftest unsubscribed-caller-gets-nil
  (let [store (ref/make-store)]
    (wm-registry/set-store! store)
    (write! store "ling-a" "k" "x")
    (is (nil? (block/emitter {:caller-id "ling-z"})))
    (is (nil? (block/emitter {})))
    (is (nil? (block/emit store "ling-z")))))

(deftest body-is-bounded-with-50-entries-of-16k-claims
  (let [store (ref/make-store) calls (atom 0) cs (counting store calls)]
    (block/subscribe! "ling-b" ws {})
    (doseq [i (range 50)]
      (write! store "ling-a" (str "key-" i) (apply str (repeat 16384 (char (+ 97 (mod i 26)))))))
    (loop [n 0 delivered #{}]
      (let [b (block/emit cs "ling-b")]
        (if (nil? b)
          (is (= 50 (count delivered)) "the drain delivers every key exactly once, then stops")
          (let [printed (pr-str b)]
            (is (<= (count printed) 3800) (str "body " (count printed) " chars"))
            (is (every? #(<= (count (:claim %)) 403) (:entries b)) "claims clipped to 400")
            (is (= b (edn/read-string printed)) "the body reads back")
            (is (empty? (filter delivered (map :key (:entries b)))) "no key twice")
            (is (< n 60))
            (recur (inc n) (into delivered (map :key (:entries b))))))))))

(deftest one-oversized-entry-cannot-stall-the-cursor
  (let [store (ref/make-store) big (apply str (repeat 9000 "s"))]
    (block/subscribe! "ling-b" ws {})
    (let [r (ports/put-cas! store {:workspace-id ws :key "huge" :claim "c" :sha big :branch big
                                   :supersedes nil :owner {:agent "ling-a"} :status :working} nil)]
      (block/note-write! "ling-a" (:entry r)))
    (write! store "ling-a" "after" "behind it")
    (loop [n 0 delivered #{}]
      (if-let [b (block/emit store "ling-b")]
        (do (is (<= (count (pr-str b)) 3800))
            (is (pos? (:n b)) "a body always carries an entry")
            (is (< n 5))
            (recur (inc n) (into delivered (map :key (:entries b)))))
        (is (= #{"huge" "after"} delivered) "both delivered, the cursor moved past the oversized one")))
    (is (nil? (block/emit store "ling-b")))))

(deftest wire-entry-clips-every-string
  (let [w (block/wire-entry {:key (apply str (repeat 128 "k")) :revision 1 :status :working
                             :owner {:agent (apply str (repeat 128 "o"))}
                             :claim (apply str (repeat 5000 "c")) :sha (apply str (repeat 5000 "s"))
                             :branch (apply str (repeat 5000 "b")) :supersedes "20261206000000-00000000"})]
    (is (<= (count (:claim w)) 403))
    (is (<= (count (:sha w)) 67))
    (is (<= (count (:branch w)) 259))
    (is (<= (count (pr-str w)) 1200))))

(deftest idle-subscriber-does-no-store-query
  (let [store (ref/make-store) calls (atom 0) cs (counting store calls)]
    (wm-registry/set-store! cs)
    (block/subscribe! "ling-b" ws {})
    (write! store "ling-a" "k" "first")
    (is (some? (block/emitter {:caller-id "ling-b"})))
    (is (= 1 @calls))
    (testing "nothing written since: no query, no block"
      (dotimes [_ 20] (is (nil? (block/emitter {:caller-id "ling-b"}))))
      (is (= 1 @calls)))
    (testing "a write wakes it"
      (write! store "ling-a" "k2" "second")
      (is (= ["k2"] (map :key (:entries (block/emitter {:caller-id "ling-b"})))))
      (is (= 2 @calls)))))

(deftest cursor-advances-only-over-emitted-entries
  (let [store (ref/make-store)]
    (block/subscribe! "ling-b" ws {})
    (doseq [i (range 12)] (write! store "ling-a" (str "k" i) (apply str (repeat 2000 "x"))))
    (let [b (block/emit store "ling-b")
          emitted (set (map :key (:entries b)))
          cur (block/cursor-of "ling-b" ws)]
      (is (:more? b))
      (is (< 0 (count emitted) 12))
      (is (= emitted (set (keys cur))) "the cursor names exactly the emitted keys")
      (is (= 12 (+ (count emitted) (count (:entries (ports/delta-since store ws cur nil)))))))))

(deftest own-writes-are-not-echoed
  (let [store (ref/make-store)]
    (block/subscribe! "ling-a" ws {})
    (write! store "ling-a" "mine" "my claim")
    (is (nil? (block/emit store "ling-a")) "nothing new from others")
    (is (= {"mine" 1} (block/cursor-of "ling-a" ws)) "but the cursor moved past it")
    (write! store "ling-b" "theirs" "their claim")
    (is (= ["theirs"] (map :key (:entries (block/emit store "ling-a")))))))

(deftest most-recently-written-workspace-first
  (let [store (ref/make-store) ws2 "20261206143613-0dd38bc2"]
    (block/subscribe! "ling-b" ws {})
    (block/subscribe! "ling-b" ws2 {})
    (write! store "ling-a" "k" "in ws")
    (let [r (ports/put-cas! store {:workspace-id ws2 :key "k" :claim "in ws2"
                                   :owner {:agent "ling-a"} :status :working} nil)]
      (block/note-write! "ling-b" (:entry r)))
    (is (= ws2 (:ws (block/emit store "ling-b"))) "the caller's own write moved ws2 first")
    (is (= ws (:ws (block/emit store "ling-b"))))))

(deftest unsubscribe-and-no-store
  (let [store (ref/make-store)]
    (block/subscribe! "ling-b" ws {})
    (write! store "ling-a" "k" "x")
    (is (nil? (block/emitter {:caller-id "ling-b"})) "no store installed: nil, never a throw")
    (block/unsubscribe! "ling-b" ws)
    (wm-registry/set-store! store)
    (is (nil? (block/emitter {:caller-id "ling-b"})))))

(deftest out-of-scope-workspace-is-never-emitted
  (let [store (ref/make-store) calls (atom 0) cs (counting store calls)]
    (wm-registry/set-store! cs)
    (block/subscribe! "ling-b" ws {})
    (write! store "ling-a" "k" "secret")
    (block/set-visible! (fn [w] (not= ws w)))
    (try
      (is (nil? (block/emitter {:caller-id "ling-b"})) "the gate refuses before the emit")
      (is (zero? @calls) "and before any store read")
      (is (not (block/subscribed? "ling-b" ws)) "the subscription is dropped")
      (finally (block/set-visible! nil)))
    (testing "with the gate open the block emits"
      (block/subscribe! "ling-b" ws {})
      (is (= ["k"] (map :key (:entries (block/emitter {:caller-id "ling-b"}))))))))
