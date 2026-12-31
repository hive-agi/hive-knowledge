;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.graph.lifecycle-index
  "Port: the KG reads and writes the crystal edge lifecycle (:ch/a promotion
   backfill, :ch/b decay) makes, in pages of the :kg-edge/last-verified
   value index.

   :kg-edge/last-verified is the one edge attribute the host keeps in its
   value-first index (:db/index true). Walking it from a cursor touches only
   the datoms of one page, so a lifecycle call costs O(page) however large
   the graph is. Relation, scope and confidence are not indexed; they are
   pulled for the page's rows and filtered by the pure planner
   (crystal.lifecycle-budget).

   `*lifecycle-index*` is read per call, so a suite binds a recording stub
   (the same seam as graph.edge-reader/*edge-reader*). The default reads the
   host's KG snapshot and writes through the host's edge functions."
  (:require [hive-knowledge.host.kg :as host-kg]
            [malli.core :as m]))

(def index-attr
  "The value-indexed edge attribute pages are read from."
  :kg-edge/last-verified)

(def row-pattern
  "Attributes pulled for every row of a page."
  [:kg-edge/id :kg-edge/from :kg-edge/to :kg-edge/relation
   :kg-edge/scope :kg-edge/confidence :kg-edge/last-verified])

(defprotocol ILifecycleIndex
  "Port: index-ordered edge pages and the edge writes the lifecycle makes."
  (-rows-after [this cursor limit]
    "At most `limit` edge rows (`row-pattern` keys plus :db/eid) in ascending
     [last-verified eid] order, strictly after `cursor` ([millis eid], nil =
     from the start).")
  (-row-count [this]
    "Edges in the index (an upper bound on one pass), or nil when unknown.")
  (-update-confidence! [this edge-id confidence])
  (-remove-edge! [this edge-id])
  (-edge-exists? [this from to relation])
  (-add-edge! [this edge]))

;; =============================================================================
;; Engine-generic index reads over a db value
;; =============================================================================

(def ^:private engine-fns
  "Snapshot class namespace -> [seek-datoms pull-many datoms value-index]."
  {"datahike.db"   ['datahike.api/seek-datoms 'datahike.api/pull-many 'datahike.api/datoms :avet]
   "datascript.db" ['datascript.core/seek-datoms 'datascript.core/pull-many 'datascript.core/datoms :avet]
   "datalevin.db"  ['datalevin.core/seek-datoms 'datalevin.core/pull-many 'datalevin.core/datoms :ave]})

(defn engine-of
  "Namespace part of a db value's class name (\"datahike.db\"); nil for nil."
  [db]
  (when db
    (let [n (.getName (class db))
          i (.lastIndexOf n ".")]
      (when (pos? i) (subs n 0 i)))))

(m/=> engine-of [:=> [:cat :any] [:maybe :string]])

(defn- engine [db]
  (when-let [[seek pull-many datoms idx] (get engine-fns (engine-of db))]
    {:seek (requiring-resolve seek) :pull-many (requiring-resolve pull-many)
     :datoms (requiring-resolve datoms) :index idx}))

(defn- millis [v]
  (if (instance? java.util.Date v) (.getTime ^java.util.Date v) 0))

(defn after-cursor?
  "True when index position [millis eid] lies strictly after `cursor`."
  [cursor ms eid]
  (or (nil? cursor)
      (let [[cm ce] cursor]
        (or (> ms cm) (and (== ms cm) (> eid ce))))))

(m/=> after-cursor? [:=> [:cat [:maybe [:tuple :int :int]] :int :int] :boolean])

(defn db-rows-after
  "Rows of `db` after `cursor`, at most `limit`, read by seeking the value
   index to the cursor's timestamp. An unknown engine answers []."
  [db cursor limit]
  (if-let [{:keys [seek pull-many index]} (engine db)]
    (let [start  (some-> cursor first (java.util.Date.))
          datoms (if start
                   (seek db index index-attr start)
                   (seek db index index-attr))
          eids   (into []
                       (comp (take-while #(= index-attr (:a %)))
                             (filter #(after-cursor? cursor (millis (:v %)) (:e %)))
                             (map :e)
                             (take limit))
                       datoms)
          pulled (if (seq eids) (pull-many db (conj row-pattern :db/id) eids) [])]
      (into []
            (keep (fn [row]
                    (when (:kg-edge/id row)
                      (-> row (assoc :db/eid (:db/id row)) (dissoc :db/id)))))
            pulled))
    []))

(m/=> db-rows-after [:=> [:cat :any [:maybe [:tuple :int :int]] pos-int?] [:vector :map]])

(defn db-row-count
  "Datoms of the index attribute in `db`; nil for an unknown engine."
  [db]
  (when-let [{:keys [datoms index]} (engine db)]
    (count (datoms db index index-attr))))

(m/=> db-row-count [:=> [:cat :any] [:maybe nat-int?]])

;; =============================================================================
;; Adapter
;; =============================================================================

(defrecord DbLifecycleIndex [db-fn writes]
  ILifecycleIndex
  (-rows-after [_ cursor limit] (db-rows-after (db-fn) cursor limit))
  (-row-count [_] (db-row-count (db-fn)))
  (-update-confidence! [_ id c] ((:update-confidence! writes) id c))
  (-remove-edge! [_ id] ((:remove-edge! writes) id))
  (-edge-exists? [_ from to rel] ((:edge-exists? writes) from to rel))
  (-add-edge! [_ edge] ((:add-edge! writes) edge)))

(defn db-lifecycle-index
  "An ILifecycleIndex reading the db value `db-fn` answers per call and
   writing through `writes` {:update-confidence! :remove-edge! :edge-exists?
   :add-edge!}. The host default and a fixture store are both built here."
  [db-fn writes]
  (->DbLifecycleIndex db-fn writes))

(m/=> db-lifecycle-index
      [:=> [:cat ifn? [:map [:update-confidence! ifn?] [:remove-edge! ifn?]
                       [:edge-exists? ifn?] [:add-edge! ifn?]]]
       :any])

(defn host-lifecycle-index
  "The default: the host KG's current snapshot and its edge writes."
  []
  (db-lifecycle-index
   host-kg/db-snapshot
   {:update-confidence! host-kg/update-edge-confidence!
    :remove-edge!       host-kg/remove-edge!
    :edge-exists?       (fn [from to rel] (some? (host-kg/find-edge from to rel)))
    :add-edge!          host-kg/add-edge!}))

(m/=> host-lifecycle-index [:=> [:cat] :any])

(def ^:dynamic *lifecycle-index*
  "The ILifecycleIndex the lifecycle cycles use, read per call; nil means
   the host default."
  nil)

(defn current
  "The bound ILifecycleIndex, else the host default."
  []
  (or *lifecycle-index* (host-lifecycle-index)))

(m/=> current [:=> [:cat] :any])
