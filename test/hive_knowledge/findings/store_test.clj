;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.findings.store-test
  "The findings boundary against a stub IMemoryStore and a stub card sink."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-knowledge.findings.core :as fc]
            [hive-knowledge.findings.store :as fs]
            [hive-spi.memory.ports :as ports]))

(defrecord StubStore [entries mode writes]
  ports/IMemoryStore
  (add-entry! [_ entry]
    (swap! writes conj :add)
    (if (= :refuse @mode)
      {:status :refused}
      (let [id (or (:id entry) (str "e" (inc (count @entries))))]
        (swap! entries assoc id (assoc entry :id id))
        id)))
  (get-entry [_ id]
    (if (= :down @mode)
      {:success? false :error :circuit-open}
      (get @entries id)))
  (update-entry! [_ id updates]
    (swap! writes conj :update)
    (when (and (not= :refuse @mode) (contains? @entries id))
      (get (swap! entries update id merge updates) id)))
  (query-entries [_ {:keys [type tags limit]}]
    (if (= :down @mode)
      {:success? false :error :circuit-open}
      (->> (vals @entries)
           (filter #(or (nil? type) (= (name type) (name (:type %)))))
           (filter #(set/subset? (set tags) (set (map str (:tags %)))))
           (take (or limit 100))
           vec))))

(defn reset-memo-fixture
  "Each test starts with an empty read-your-writes memo: the memo is process
   state, and every test hands in a fresh stub store."
  [t]
  (#'fs/reset-memo!)
  (try (t) (finally (#'fs/reset-memo!))))

(use-fixtures :each reset-memo-fixture)

(defn stub-store [] (->StubStore (atom {}) (atom :ok) (atom [])))

;; The card id comes from an AtomicLong, NOT `(inc (count @cards))`: two
;; threads that both read the same count and then assoc produced the same id,
;; so eight threads gave 8095 ids for 8400 openings and card counts in the
;; concurrency tests were unreliable (review round 4, N14). The counter and
;; the map are now independent, so an id is unique whatever the interleaving.
(defrecord StubSink [cards calls fail? next-id]
  fs/ICardSink
  (open-card! [_ request]
    (swap! calls conj [:open request])
    (if fail?
      {:err {:error :kanban/provider-unavailable}}
      (let [id (str "card-" (.incrementAndGet ^java.util.concurrent.atomic.AtomicLong next-id))]
        (swap! cards assoc id {:id id :request request :lines []})
        {:ok {:id id}})))
  (append-line! [_ card-id line]
    (swap! calls conj [:append card-id line])
    (if (contains? @cards card-id)
      (do (swap! cards update-in [card-id :lines] conj line) {:ok {:id card-id}})
      {:err {:error :kanban/not-found}})))

(defn stub-sink
  ([] (stub-sink false))
  ([fail?] (->StubSink (atom {}) (atom []) fail?
                       (java.util.concurrent.atomic.AtomicLong.))))

(def finding
  {:finding/source :hive-test :finding/kind :failed :finding/detected-at :e2e
   :finding/run "run-1" :finding/service "billing"
   :finding/subject "billing.handlers/charge" :finding/layer :http
   :finding/reason :status-mismatch})

(deftest first-sighting-adds-one-entry-and-one-card
  (let [store (stub-store) sink (stub-sink)
        r (fs/record! store sink (assoc finding :finding/replay {:store "s" :run "rp-1" :pin {}}))
        entry (get @(:entries store) (:finding-id r))]
    (is (= :opened (:status r)))
    (is (= 1 (:count r)))
    (is (= "card-1" (:card-id r)))
    (is (= "finding" (:type entry)))
    (is (some #{"finding-count:1"} (:tags entry)))
    (is (some #{"finding-status:open"} (:tags entry)))
    (is (some #{(str "finding-fp:" (fc/fingerprint finding))} (:tags entry)))
    (is (some #{"run:run-1"} (:tags entry)))
    (is (some #{"source:hive-test"} (:tags entry)))
    (is (some #{"finding-card:card-1"} (:tags entry)) "the card id is kept on the entry")
    (let [req (:request (get @(:cards sink) "card-1"))]
      (is (= "[FINDING] billing.handlers/charge: status-mismatch" (:title req)))
      (is (= #{"finding" (str "finding-fp:" (fc/fingerprint finding)) "run:run-1" "replay:rp-1"}
             (set (:tags req)))))))

(deftest same-finding-twice-is-one-entry-one-card-count-two
  (let [store (stub-store) sink (stub-sink)
        a (fs/record! store sink finding)
        b (fs/record! store sink (assoc finding :finding/run "run-2"))]
    (is (= :opened (:status a)))
    (is (= :sighted (:status b)))
    (is (= (:finding-id a) (:finding-id b)))
    (is (= 1 (count @(:entries store))) "one entry")
    (is (= 1 (count @(:cards sink))) "one card")
    (is (= 2 (:count b)))
    (is (= "card-1" (:card-id b)))
    (let [tags (:tags (get @(:entries store) (:finding-id a)))]
      (is (some #{"finding-count:2"} tags))
      (is (some #{"run:run-2"} tags)))
    (is (= 1 (count (get-in @(:cards sink) ["card-1" :lines]))) "one appended line")
    (is (re-find #"run run-2" (first (get-in @(:cards sink) ["card-1" :lines]))))))

(deftest different-findings-are-different-entries
  (let [store (stub-store) sink (stub-sink)]
    (fs/record! store sink finding)
    (fs/record! store sink (assoc finding :finding/subject "billing.handlers/refund"))
    (is (= 2 (count @(:entries store))))
    (is (= 2 (count @(:cards sink))))))

(deftest invalid-finding-writes-nothing
  (let [store (stub-store) sink (stub-sink)]
    (doseq [k [:incomplete :unproven :stale]]
      (is (= :invalid (:status (fs/record! store sink (assoc finding :finding/kind k))))))
    (is (= :invalid (:status (fs/record! store sink (dissoc finding :finding/run)))))
    (testing "a whitespace-only service is refused at the store API, not only by the verb"
      (let [r (fs/record! store sink (assoc finding :finding/service "   "))]
        (is (= :invalid (:status r)))
        (is (= ["must not be blank"] (get-in r [:errors :finding/service])))))
    (is (empty? @(:writes store)))
    (is (empty? @(:calls sink)))))

(deftest a-failed-read-writes-nothing
  (let [store (stub-store) sink (stub-sink)]
    (reset! (:mode store) :down)
    (let [r (fs/record! store sink finding)]
      (is (= :store-unavailable (:status r)))
      (is (= (fc/fingerprint finding) (:fingerprint r))))
    (is (empty? @(:writes store)))
    (is (empty? @(:calls sink)) "no card either")
    (is (empty? @(:entries store)))
    (testing "resolve and list say so too"
      (is (= :store-unavailable (:status (fs/resolve! store "e1" {:resolution :wontfix}))))
      (is (= :store-unavailable (:status (fs/list-open store 5)))))))

(deftest a-refused-write-is-not-written
  (let [store (stub-store) sink (stub-sink)]
    (reset! (:mode store) :refuse)
    (is (= :not-written (:status (fs/record! store sink finding))))
    (is (empty? @(:calls sink)) "no card for an entry that did not land")))

(deftest a-card-failure-does-not_lose_the_finding
  (let [store (stub-store) sink (stub-sink true)
        r (fs/record! store sink finding)]
    (is (= :opened (:status r)))
    (is (= :kanban/provider-unavailable (get-in r [:card-error :error])))
    (is (= 1 (count @(:entries store))))))

(deftest resolve-fixed-needs-the-fault-record
  (let [store (stub-store) sink (stub-sink)
        id (:finding-id (fs/record! store sink finding))]
    (testing "refused without :prevented-by, nothing written"
      (let [before @(:writes store)
            r (fs/resolve! store id {:resolution :fixed :introduced-at :code})]
        (is (= :invalid (:status r)))
        (is (contains? (:errors r) :prevented-by))
        (is (= before @(:writes store)))))
    (is (= :invalid (:status (fs/resolve! store id {:resolution :fixed :prevented-by "g"}))))
    (testing "wrong id, wrong type"
      (is (= :invalid (:status (fs/resolve! store "missing" {:resolution :wontfix}))))
      (swap! (:entries store) assoc "n" {:id "n" :type "note" :tags []})
      (is (= :invalid (:status (fs/resolve! store "n" {:resolution :wontfix})))))
    (testing "refused without :ref and :branch, nothing written"
      (let [before @(:writes store)
            r (fs/resolve! store id {:resolution :fixed :introduced-at :design :prevented-by "law/charge-positive"})]
        (is (= :invalid (:status r)))
        (is (= #{:ref :branch} (set (keys (:errors r)))))
        (is (= before @(:writes store)))))
    (let [r (fs/resolve! store id {:resolution :fixed :introduced-at :design :prevented-by "law/charge-positive"
                                   :ref "abc123" :branch "staging"})]
      (is (= :resolved (:status r)))
      (is (some #{"finding-status:resolved/fixed"} (:tags (get @(:entries store) id))))
      (is (some #{"finding-resolution-branch:staging"} (:tags (get @(:entries store) id)))))
    (testing "seen again: reopened, regression counted, still one card"
      (let [r (fs/record! store sink (assoc finding :finding/run "run-3"))
            tags (:tags (get @(:entries store) id))]
        (is (= :sighted (:status r)))
        (is (:regression? r))
        (is (some #{"finding-status:open"} tags))
        (is (some #{"finding-regressions:1"} tags))
        (is (= 1 (count @(:cards sink))))))))

(deftest list-open-orders-by-count-and-reports-pairs
  (let [store (stub-store) sink (stub-sink)
        f2 (assoc finding :finding/subject "b/op" :finding/detected-at :tlc)
        f3 (assoc finding :finding/subject "c/op")]
    (fs/record! store sink finding)
    (fs/record! store sink f2) (fs/record! store sink (assoc f2 :finding/run "r2"))
    (fs/record! store sink (assoc f2 :finding/run "r3"))
    (fs/record! store sink f3) (fs/record! store sink (assoc f3 :finding/run "r2"))
    (let [{:keys [status rows pairs]} (fs/list-open store 10)]
      (is (= :ok status))
      (is (= [3 2 1] (mapv :count rows)))
      (is (= {[nil :tlc] 1 [nil :e2e] 2} pairs)))
    (is (= 1 (count (:rows (fs/list-open store 1)))))
    (is (= 3 (count (:rows (fs/list-open store 10 {:source :hive-test})))))
    (is (= 2 (count (:rows (fs/list-open store 10 {:run "r2"})))))
    (testing "a resolved finding is not listed"
      (fs/resolve! store (:id (first (:rows (fs/list-open store 1)))) {:resolution :wontfix})
      (is (= 2 (count (:rows (fs/list-open store 10))))))))
