(ns hive-knowledge.working-memory.activation-test
  "IActivation: brief, settled before live, KG neighbours 1-2 hops, and a
   cursor that lies past exactly the entries returned, so the delta from it
   delivers only what activation left out."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.working-memory.activation :as act]
            [hive-spi.working-memory.ports :as ports]
            [hive-spi.working-memory.reference-store :as ref]))

(def ws "20261206145338-62fa303d")
(def n1 "20261206000001-00000001")
(def n2 "20261206000002-00000002")
(def n3 "20261206000003-00000003")

(defn put! [store k claim status]
  (let [r (ports/put-cas! store {:workspace-id ws :key k :claim claim
                                 :owner {:agent "ling-a"} :status :working} nil)]
    (if (= :working status)
      (:entry r)
      (:entry (ports/put-cas! store (assoc (:entry r) :status status) (get-in r [:entry :revision]))))))

(defn deps [store subs]
  {:store (constantly store)
   :resolve-workspace {ws {:kind :card :title "Build it" :description "Do the thing."}}
   :edges {ws [{:from n1 :to ws :relation :derived-from}
               {:from ws :to n2 :relation :depends-on}
               {:from ws :to "not-an-id" :relation :relates}]
           n2 [{:from n2 :to n3 :relation :refines}
               {:from n2 :to ws :relation :depends-on}]}
   :subscribe! (fn [c w cur seen] (swap! subs conj [c w cur seen]))
   :write-count (constantly 7)})

(deftest bundle-shape-and-order
  (let [store (ref/make-store) subs (atom [])
        _ (put! store "live" "in flight" :working)
        _ (put! store "done" "settled claim" :settled)
        _ (put! store "gone" "dropped" :abandoned)
        a (ports/activate (act/activator (deps store subs)) ws {:caller "ling-b"})]
    (is (= ws (:workspace-id a)))
    (is (str/starts-with? (:brief a) (str "Card " ws ": Build it")))
    (is (str/includes? (:brief a) "Do the thing."))
    (is (= ["done" "live"] (map :key (:entries a))) "settled first, then live; abandoned left out")
    (is (= [{:id n1 :relation :derived-from :hops 1} {:id n2 :relation :depends-on :hops 1}] (:refs a)))
    (is (= 1 (:settled a)))
    (is (= 1 (:live a)))))

(deftest two-hops
  (let [a (act/activate* (deps (ref/make-store) (atom [])) ws {:hops 2})]
    (is (= #{n1 n2 n3} (set (map :id (:refs a)))))
    (is (= 2 (:hops (first (filter #(= n3 (:id %)) (:refs a))))))))

(deftest cursor-lies-past-the-returned-entries
  (let [store (ref/make-store) subs (atom [])
        _ (doseq [i (range 6)] (put! store (str "k" i) (apply str (repeat 900 (str i))) (if (even? i) :settled :working)))
        a (act/activate* (deps store subs) ws {:max-chars 2500 :caller "ling-b"})
        returned (set (map :key (:entries a)))
        rest-d (ports/delta-since store ws (:cursor a) nil)]
    (is (< 0 (count returned) 6) "the budget cut some entries")
    (is (:more? a))
    (is (= (into {} (map (juxt :key :revision)) (:entries a)) (:cursor a)) "cursor covers exactly what was returned")
    (is (empty? (filter returned (map :key (:entries rest-d)))) "nothing returned is re-delivered")
    (is (= 6 (+ (count returned) (count (:entries rest-d)))) "everything else is delivered")
    (testing "the caller is subscribed from that cursor; not marked current, since entries were left out"
      (is (= [["ling-b" ws (:cursor a) nil]] @subs)))))

(deftest full-read-marks-the-subscriber-current
  (let [store (ref/make-store) subs (atom [])]
    (put! store "a" "x" :working)
    (act/activate* (deps store subs) ws {:caller "ling-b"})
    (is (= 7 (last (first @subs))))))

(defn counting
  "STORE whose delta-since records each call's opts and delivered chars in LOG."
  [store log]
  (reify ports/IWorkingMemoryStore
    (get-entry [_ w k] (ports/get-entry store w k))
    (put-cas! [_ e r] (ports/put-cas! store e r))
    (watch! [_ w k f] (ports/watch! store w k f))
    (delta-since [_ w c o]
      (let [d (ports/delta-since store w c o)]
        (swap! log conj {:opts o :chars (reduce + 0 (map #(count (pr-str %)) (:entries d)))})
        d))))

(deftest activation-reads-with-a-bound
  (let [store (ref/make-store) log (atom [])]
    (doseq [i (range 200)] (put! store (str "k" (format "%03d" i)) (apply str (repeat 2000 "x")) :working))
    (let [a (act/activate* (assoc (deps (counting store log) (atom [])) :store (constantly (counting store log)))
                           ws {:max-chars 6000 :caller "ling-b"})]
      (is (:more? a))
      (is (seq @log))
      (is (every? #(pos-int? (get-in % [:opts :max-chars])) @log) "every read carries :max-chars")
      (is (< (reduce + (map :chars @log)) 20000) "far less than the ~450k-char workspace"))))

(deftest unknown-workspace-is-empty
  (let [a (act/activate* (assoc (deps (ref/make-store) (atom [])) :resolve-workspace (constantly nil) :edges nil)
                         ws {})]
    (is (= [] (:entries a)))
    (is (= {} (:cursor a)))
    (is (nil? (:brief a)))))
