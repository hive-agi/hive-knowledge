;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.distill.store-write-test
  "The live write and record ports against REAL in-process stores, read
   back: the host's `memory add` handler (hive-mcp.tools.memory.crud.write/
   handle-add, the one live-ports calls) writes into an atom-backed
   IMemoryStore registered for this test only, and the synthetic, its
   verdict and the derived-from edges go to a fresh per-thread DataScript KG
   (hive-mcp's datascript-fixture). Nothing reaches the live runtime: the
   prior memory store is put back afterwards and the KG store is the
   fixture's own."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [hive-knowledge.distill.config :as config]
            [hive-knowledge.distill.crystallize :as cz]
            [hive-knowledge.distill.live :as live]
            [hive-knowledge.graph.synthetic :as synth]
            [hive-knowledge.host.kg :as host-kg]
            [hive-mcp.knowledge-graph.store.fixtures :as kg-fixtures]
            [hive-mcp.protocols.memory :as mem]))

(defn- atom-store
  "An IMemoryStore over the map atom `a` (entry id -> entry)."
  [a]
  (reify mem/IMemoryStore
    (connect! [_ _] {:success? true})
    (disconnect! [_] nil)
    (connected? [_] true)
    (health-check [_] {:healthy? true})
    (add-entry! [_ e]
      (let [id (or (:id e) (str "entry-" (count @a)))]
        (swap! a assoc id (assoc e :id id))
        id))
    (get-entry [_ id] (get @a id))
    (update-entry! [_ id updates] (swap! a update id merge updates) (get @a id))
    (delete-entry! [_ id] (swap! a dissoc id) true)
    (query-entries [_ _] (vec (vals @a)))
    (search-similar [_ _ _] [])
    (supports-semantic-search? [_] false)
    (cleanup-expired! [_] 0)
    (entries-expiring-soon [_ _ _] [])
    (find-duplicate [_ _ _ _] nil)
    (store-status [_] {:backend "distill-test-atom"})
    (reset-store! [_] (reset! a {}))))

(def ^:private entries (atom {}))

(defn- memory-store-fixture
  [f]
  (let [prev (when (mem/store-set?) (mem/get-store))]
    (reset! entries {})
    (mem/set-store! (atom-store entries))
    (try (f)
         (finally (if prev (mem/set-store! prev) (mem/reset-active-store!))))))

(defn- schema-fixture
  "The synthetic schema must be registered before the KG store is built."
  [f]
  (synth/register-schema!)
  (f))

(use-fixtures :each schema-fixture kg-fixtures/datascript-fixture memory-store-fixture)

(deftest write-and-record-read-back-from-the-stores
  (let [members #{"member-a" "member-b" "member-c"}
        sid     (synth/create-synthetic! {:type :semantic-cluster :members members
                                          :label "cluster" :scope "distill-store-test"})
        ports   (live/live-ports (config/normalize {:enabled? true :entry-duration "medium"}))
        view    (cz/synthetic->view (synth/get-synthetic sid))
        ;; :principle, a built-in type: a first-seen type (:learning) makes the
        ;; host handler auto-register it and write that into the user's
        ;; config.edn, which a test must never do.
        draft   (cz/entry-draft view {:action :create :type :principle :title "T" :content "C"}
                                {:entry-duration "medium"})
        eid     ((:write-entry! ports) draft)
        _       ((:record! ports) sid {:status :created :entry-id eid :at 1000})
        entry   (get @entries eid)
        node    (synth/get-synthetic sid)]
    (is (string? eid) "the handler answered an entry id")
    (is (= #{eid} (set (keys @entries))) "exactly one entry, in the test store")
    (is (= "principle" (:type entry)))
    (is (= "medium" (:duration entry)))
    (is (= ["emerged" "emerged-pending" (str "synthetic:" sid) "scope:project:distill-store-test"]
           (:tags entry)))
    (is (= "distill-store-test" (:project-id entry)) "the scope tag set the project")
    (is (re-find #"Emerged from synthetic" (:content entry)))
    (is (= :created (:kg-synthetic/distill-status node)))
    (is (= eid (:kg-synthetic/distill-entry node)))
    (is (= (java.util.Date. 1000) (:kg-synthetic/distill-at node)))
    (is (= members
           (set (keep #(when (= :derived-from (:kg-edge/relation %)) (:kg-edge/to %))
                      (host-kg/get-edges-from eid))))
        "one derived-from edge per member")))

(deftest a-refusal-is-recorded-on-the-node-and-writes-nothing
  (let [sid   (synth/create-synthetic! {:type :semantic-cluster :members #{"x" "y"}
                                        :scope "distill-store-test"})
        ports (live/live-ports (config/normalize {:enabled? true}))]
    ((:record! ports) sid {:status :refused :reason "no shared claim" :at 2000})
    (let [node (synth/get-synthetic sid)]
      (is (= :refused (:kg-synthetic/distill-status node)))
      (is (= "no shared claim" (:kg-synthetic/distill-reason node)))
      (is (nil? (:kg-synthetic/distill-entry node))))
    (is (empty? @entries))))
