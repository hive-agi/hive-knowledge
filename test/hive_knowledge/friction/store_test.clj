;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.friction.store-test
  "The friction boundary against a stub IMemoryStore: a record over an atom,
   handed in through the port, never a redefinition of the live store."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.set :as set]
            [hive-spi.memory.ports :as ports]
            [hive-knowledge.friction.addon :as addon]
            [hive-knowledge.friction.store :as fs]
            [hive-schemas.test :as hst]
            [hive-knowledge.friction.schema :as s]
            [hive-test.golden :refer [deftest-golden]]
            [hive-knowledge.friction.hypothesizer :as hz]
            [hive-test.trifecta :refer [deftrifecta]]
            [clojure.test.check.generators :as gen]
            [clojure.edn]))

(defrecord StubStore [entries refuse?]
  ports/IMemoryStore
  (add-entry! [_ entry]
    (if refuse?
      {:status :refused}
      (let [id (str "e" (inc (count @entries)))]
        (swap! entries assoc id (assoc entry :id id))
        id)))
  (get-entry [_ id] (get @entries id))
  (update-entry! [_ id updates]
    (when (and (not refuse?) (contains? @entries id))
      (get (swap! entries update id merge updates) id)))
  (query-entries [_ {:keys [type tags limit]}]
    (->> (vals @entries)
         (filter #(or (nil? type) (= (name type) (name (:type %)))))
         (filter #(set/subset? (set tags) (set (:tags %))))
         (take (or limit 100))
         vec)))

(defn- stub
  ([] (stub false))
  ([refuse?] (->StubStore (atom {}) refuse?)))

(def report
  {:tool "mcp__hive__memory" :command "add" :kind :discoverability
   :cost :papercut :observed "ack carries no entry id" :origin :explicit
   :agent-id "coordinator"})

(deftest first-report-is-recorded-repeat-is-a-sighting
  (let [store  (stub)
        first! (fs/record! store report)
        again  (fs/record! store (assoc report :agent-id "ling-1" :cost :detour))]
    (is (= :recorded (:status first!)))
    (is (= :sighted (:status again)))
    (is (= (:id first!) (:id again)) "one entry, not a duplicate")
    (is (= 2 (:count again)))
    (testing "the entry lands in the owner's project"
      (is (= "hive-mcp" (:project-id (get @(:entries store) (:id first!)))))))
  (testing "top-open reads it back worst first"
    (let [store (stub)]
      (fs/record! store report)
      (fs/record! store (assoc report :command "search" :observed "slow" :cost :blocked))
      (is (= ["memory/search" "memory/add"] (mapv :tool-cmd (fs/top-open store 5)))))))

(deftest invalid-and-refused-writes-say-so
  (is (= :invalid (:status (fs/record! (stub) (dissoc report :observed)))))
  (is (= :not-written (:status (fs/record! (stub true) report)))))

(deftest resolve-refused-write-and-wrong-type
  (let [store (stub)
        id (:id (fs/record! store report))
        fixed {:resolution :fixed :ref "c0ffee" :branch "main"}]
    (swap! (:entries store) assoc "other" {:id "other" :type "note" :tags ["friction-status:open"]})
    (is (= :invalid (:status (fs/resolve! store "other" fixed))))
    (is (= :invalid (:status (fs/resolve! store "missing" fixed))))
    (let [refusing (->StubStore (:entries store) true)]
      (is (= :not-written (:status (fs/resolve! refusing id fixed))))
      (is (some #{"friction-status:open"} (:tags (get @(:entries store) id)))))))

(deftest params-translate-without-colliding-with-memory-params
  (is (= {:tool "mcp__hive__code" :command "carto multi" :kind :wrong-doc
          :cost :papercut :observed "stale command name" :origin :explicit
          :agent-id "a1" :agent-kind :ling}
         (addon/params->report {:target_tool "mcp__hive__code" :target_command "carto multi"
                                :kind "wrong-doc" :observed " stale command name "
                                :agent_id "a1" :agent_kind "ling"}))))

;; =============================================================================
;; Facets over the `m/=>` contracts
;; =============================================================================

(defn record-into-fresh-store
  "record! a generated REPORT into a fresh stub store, twice: the second
   call is a sighting of the first."
  [report]
  (let [store (stub)]
    [(fs/record! store report) (fs/record! store report)]))

;; Every valid report is recorded, then sighted on the same entry.
(hst/deftrifecta-from-schema record-then-sight
  hive-knowledge.friction.store-test/record-into-fresh-store
  {:in        s/FrictionReport
   :out       [:tuple fs/RecordResult fs/RecordResult]
   :rel       (fn [_ [a b]]
                (and (= :recorded (:status a)) (= :sighted (:status b))
                     (= (:id a) (:id b)) (= 2 (:count b))))
   :num-tests 100})

(deftest-golden store-outcomes-golden
  "test/golden/friction/store-outcomes.edn"
  (let [store (stub)
        id    (:id (fs/record! store report))]
    {:recorded    (fs/record! (stub) report)
     :invalid     (fs/record! (stub) (assoc report :kind :mood))
     :refused     (:status (fs/record! (stub true) report))
     :resolved    (fs/resolve! store id {:resolution :fixed :ref "c0ffee" :branch "staging"})
     :again       (fs/resolve! store id {:resolution :fixed :ref "c0ffee" :branch "staging"})
     :missing     (fs/resolve! store "nope" {:resolution :stale})
     :top-open    (fs/top-open nil 5)
     :pending     (fs/pending-hypotheses nil 5)}))

(defrecord FlakyHypStore [delegate]
  ports/IMemoryStore
  (add-entry! [_ entry] (ports/add-entry! delegate entry))
  (get-entry [_ id] (ports/get-entry delegate id))
  (update-entry! [_ id updates] (ports/update-entry! delegate id updates))
  (query-entries [_ opts]
    (if (= ["friction-hyp"] (:tags opts))
      ;; what the live milvus-backed store answered on a 6s scalar timeout
      {:error :milvus/read-incomplete :failed [{:message "timed out"}] :partial []}
      (ports/query-entries delegate opts))))

(deftest a-failed-read-of-prior-hypotheses-asks-nothing
  (let [store (stub)
        asked (atom 0)
        hz    (reify hive-knowledge.friction.hypothesizer/IHypothesizer
                (hypothesize [_ _] (swap! asked inc) []))]
    (fs/record! store report)
    (testing "the live bug: an error map read as 'no hypotheses yet' re-asked a covered key"
      (let [r (fs/hypothesize! (->FlakyHypStore store) hz 3)]
        (is (zero? @asked) "the hypothesizer is never called on a failed read")
        (is (= [] (:asked r) (:written r)))
        (is (= :hypotheses (get-in r [:skipped :read])))))
    (testing "a complete read still asks"
      (fs/hypothesize! store hz 3)
      (is (= 1 @asked)))))

(deftest entries?-tells-entries-from-a-failed-read
  (is (fs/entries? []))
  (is (fs/entries? [{:id "a"}]))
  (is (not (fs/entries? {:error :milvus/read-incomplete :partial []})))
  (is (not (fs/entries? nil))))

(defn- pending-entry [i]
  {:type "friction-hypothesis-candidate" :tags ["hypothesis-pending"] :content (str "h" i)})

(deftest pending-count-is-the-queue-size-not-a-page
  (testing "a store that cannot count: read up to the read limit"
    (let [store (stub)]
      (doseq [i (range 71)] (ports/add-entry! store (pending-entry i)))
      (ports/add-entry! store {:type "tool-friction" :tags ["friction-status:open"]})
      (is (= {:count 71 :at-least? false} (fs/pending-count store)))
      (is (= 25 (count (fs/pending-hypotheses store 25))) "the page stays a page")))
  (testing "a full read is reported as a floor"
    (let [store (stub)]
      (doseq [i (range fs/pending-count-read-limit)] (ports/add-entry! store (pending-entry i)))
      (is (= {:count fs/pending-count-read-limit :at-least? true} (fs/pending-count store)))))
  (testing "no store"
    (is (= {:count 0 :at-least? false} (fs/pending-count nil)))))

;; =============================================================================
;; A failed read is not absence
;; =============================================================================

(def store-failures
  "What a down store answers a read: the open circuit, a timeout, a backend
   error. Each is a failed read, never an absent entry."
  {:circuit-open {:success? false :error :circuit-open :retry-after 14836 :reconnecting? true}
   :timeout      {:error :milvus/read-incomplete :failed [{:message "timed out"}] :partial []}
   :error        {:success? false :error "connection refused"}})

(defrecord FailingStore [answer writes]
  ports/IMemoryStore
  (add-entry! [_ _] (swap! writes inc) "never")
  (get-entry [_ _] answer)
  (update-entry! [_ _ _] (swap! writes inc) nil)
  (query-entries [_ _] answer))

(defn- failing [k] (->FailingStore (store-failures k) (atom 0)))

(defn judge-on-failed-store
  "resolve!, record! and list-open against a store whose every read answers
   the failure K."
  [k]
  (let [store (failing k)]
    {:failure k
     :resolve (fs/resolve! store "20261107-abc" {:resolution :fixed :ref "c0ffee" :branch "staging"})
     :record  (fs/record! store report)
     :list    (fs/list-open store 5)
     :writes  @(:writes store)}))

(defn- names-the-failure? [k r]
  (and (= :store-unavailable (:status r))
       (some? (:error r))
       (= (:error (fs/read-failure (store-failures k))) (:error r))
       (re-find #"not judged" (:message r))
       (not (contains? r :errors))))

;; A failed read answers :store-unavailable naming the failure, for every
;; failure shape: never the validation message, never a write, never 0 rows.
(deftrifecta failed-read-is-not-absence
  hive-knowledge.friction.store-test/judge-on-failed-store
  {:golden-path "test/golden/friction/failed-read-is-not-absence.edn"
   :cases {:circuit-open :circuit-open :timeout :timeout :error :error}
   :gen   (gen/elements (keys store-failures))
   :pred  (fn [{:keys [failure resolve record list writes]}]
            (and (names-the-failure? failure resolve) (= "20261107-abc" (:id resolve))
                 (names-the-failure? failure record)
                 (names-the-failure? failure list)
                 (zero? writes)))
   :num-tests 30
   :mutations [["failed-read-as-wrong-type"
                (fn [k] {:failure k
                         :resolve {:status :invalid :errors {:id ["must identify a tool-friction entry"]}}
                         :record {:status :recorded :id "e1"} :list {:status :ok :rows []} :writes 1})]
               ["failed-read-as-missing"
                (fn [k] {:failure k
                         :resolve {:status :invalid :errors {:id ["tool-friction entry not found"]}}
                         :record {:status :not-written :result nil} :list {:status :ok :rows []} :writes 0})]]})

(deftest a-real-missing-id-still-gets-the-validation-message
  (let [store (stub)
        id    (:id (fs/record! store report))]
    (swap! (:entries store) assoc "other" {:id "other" :type "note" :tags []})
    (is (= {:status :invalid :errors {:id ["tool-friction entry not found"]}}
           (fs/resolve! store "missing" {:resolution :stale})))
    (is (= {:status :invalid :errors {:id ["must identify a tool-friction entry"]}}
           (fs/resolve! store "other" {:resolution :stale})))
    (is (= :resolved (:status (fs/resolve! store id {:resolution :stale}))))
    (is (= :ok (:status (fs/list-open store 5))))
    (is (= :sighted (:status (fs/record! store report))))))

(deftest friction-list-says-the-store-failed
  (with-redefs [fs/active-store (constantly (failing :circuit-open))]
    (let [r (clojure.edn/read-string {:default tagged-literal} (:text (addon/handle-friction-list {})))]
      (is (= :store-unavailable (:status r)))
      (is (not (contains? r :count)) "a failed read is never {:count 0}"))))
