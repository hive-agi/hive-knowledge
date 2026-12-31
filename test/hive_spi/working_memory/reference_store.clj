(ns hive-spi.working-memory.reference-store
  "A test-only in-memory IWorkingMemoryStore, the reference implementation
   hive-spi.working-memory.conformance is written against.

   COPIED from hive-spi v1.4.21 test/hive_spi/working_memory/
   reference_store.clj (identical at v1.4.19), code unchanged, inline comments
   trimmed: the file is test-only in hive-spi and does not ship in the jar, so
   a host that wants a store for its own tests copies it. The working-memory
   verb, consolidation, activation and block tests run against it.

   It is atom-backed, single-process and CAS-correct: put-cas! judges the
   expected revision, enforces terminal immutability and the transition
   table, keeps the key's identity, and fires watchers (a throwing watcher is
   dropped, never surfaced after the commit); delta-since re-delivers a key
   whose revision advanced and honours a size budget."
  (:require [hive-spi.working-memory.entry :as entry]
            [hive-spi.working-memory.lifecycle :as lifecycle]
            [hive-spi.working-memory.ports :as ports]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- supersedes-resolves?
  "True when ID names an entry of WORKSPACE-ID already in state M that is
   TERMINAL and is not the entry at THIS-CK. Pure."
  [m workspace-id id this-ck]
  (boolean
   (some (fn [[[w _ :as ck] e]]
           (and (= w workspace-id)
                (not= ck this-ck)
                (= (:id e) id)
                (entry/terminal? e)))
         m)))

(defrecord ReferenceStore [state watchers locks]
  ports/IWorkingMemoryStore
  (get-entry [_ workspace-id key]
    (get-in @state [(entry/workspace-key workspace-id key)]))
  (put-cas! [_ e expected-revision]
    (let [normalized (entry/normalize e)
          ck (entry/workspace-key (:workspace-id normalized) (:key normalized))
          lock (or (get @locks ck)
                   (get (swap! locks assoc ck (Object.)) ck))]
      (locking lock
        (let [outcome (atom nil)]
          (swap! state
                 (fn [m]
                   (let [current (get m ck)
                         new-status (:status normalized)
                         cur-status (:status current)]
                     (cond
                       (entry/terminal? current)
                       (do (reset! outcome {:ok? false :error :wm/terminal :current current})
                           m)

                       (and (nil? current) (entry/terminal? normalized))
                       (do (reset! outcome {:ok? false :error :wm/invalid-transition
                                            :current current})
                           m)

                       (and (some? current)
                            (not= new-status cur-status)
                            (not (lifecycle/allowed? cur-status new-status)))
                       (do (reset! outcome {:ok? false :error :wm/invalid-transition
                                            :current current})
                           m)

                       (and (some? (:supersedes normalized))
                            (not (supersedes-resolves? m (:workspace-id normalized)
                                                       (:supersedes normalized) ck)))
                       (do (reset! outcome {:ok? false :error :wm/not-found :current current})
                           m)

                       (entry/cas-ok? current expected-revision)
                       (let [stored (entry/stamp normalized current)]
                         (reset! outcome {:ok? true :entry stored})
                         (assoc m ck stored))

                       :else
                       (do (reset! outcome {:ok? false :error :wm/revision-conflict
                                            :current current})
                           m)))))
          (let [o @outcome]
            (when (:ok? o)
              (doseq [f (get @watchers ck)]
                (try (f (:entry o)) (catch Exception _ nil))))
            o)))))
  (watch! [_ workspace-id key f]
    (let [ck (entry/workspace-key workspace-id key)]
      (swap! watchers update ck (fnil conj []) f)
      (fn cancel [] (swap! watchers update ck (fn [fs] (vec (remove #(identical? % f) fs)))) nil)))
  (delta-since [_ workspace-id cursor opts]
    (let [entries (for [[[w _] e] @state :when (= w workspace-id)] e)]
      (entry/delta-of workspace-id entries cursor opts))))

(defn make-store
  "A fresh, empty ReferenceStore."
  []
  (->ReferenceStore (atom {}) (atom {}) (atom {})))

(defn store?
  "True when X is a ReferenceStore."
  [x]
  (instance? ReferenceStore x))
