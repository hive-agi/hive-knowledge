;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.crystal.lifecycle-budget
  "Bounded, resumable work for the edge lifecycle (:ch/a promotion backfill,
   :ch/b decay), so one call fits the host's lifecycle budget however large
   the graph is.

   A call walks the :kg-edge/last-verified value index from a CURSOR
   ([last-verified-millis eid] of the last row it consumed) in pages, and
   stops at whichever comes first: the end of the index (or, for decay, the
   first row still inside the staleness window: every later row is newer),
   the per-call write limit, the per-call row cap, or the per-call time cap.
   The next call resumes after the cursor; the end of a pass resets it.

   Everything here is pure except `walk-pages`, whose I/O (page reader and
   clock) arrives as arguments. Knobs come from config [:kg-lifecycle
   :budget]."
  (:require [hive-knowledge.catchup.resolve :as resolve]
            [malli.core :as m]))

;; =============================================================================
;; Config
;; =============================================================================

(def config-path "Where the budget knobs live in config.edn." [:kg-lifecycle :budget])

(def defaults
  "Per-call bounds. :max-ms leaves the host's 15 s lifecycle budget a wide
   margin; :page-size rows are pulled per index read. The clock is read
   between pages, so a call may overrun :max-ms by one page's writes: the
   page is kept small for that reason."
  {:page-size        250
   :max-rows         100000
   :max-ms           4000
   :decay-limit      1000
   :promotion-limit  20})

(def Config
  [:map
   [:page-size pos-int?]
   [:max-rows pos-int?]
   [:max-ms pos-int?]
   [:decay-limit pos-int?]
   [:promotion-limit pos-int?]])

(defn normalize
  "Pure: `raw` (anything config.edn holds) over `defaults`; a value that is
   not a positive integer keeps its default."
  [raw]
  (let [raw (if (map? raw) raw {})]
    (reduce-kv (fn [acc k dflt]
                 (let [v (get raw k)]
                   (assoc acc k (if (pos-int? v) v dflt))))
               {}
               defaults)))

(m/=> normalize [:=> [:cat :any] Config])

(defn read-config
  "The live budget config. `get-in-config` is (fn [path]) -> value, by
   default hive-mcp.config.core/get-in-config resolved now; no host or a
   throwing reader answers the defaults."
  ([] (read-config (resolve/try-resolve-sym 'hive-mcp.config.core/get-in-config)))
  ([get-in-config]
   (normalize (when get-in-config
                (try (get-in-config config-path) (catch Throwable _ nil))))))

(m/=> read-config [:function [:=> [:cat] Config] [:=> [:cat [:maybe ifn?]] Config]])

;; =============================================================================
;; Pure row logic
;; =============================================================================

(def Cursor
  "[last-verified-millis eid] of the last row consumed; nil = start of pass."
  [:maybe [:tuple :int :int]])

(defn row-millis
  "A row's :kg-edge/last-verified as epoch millis (0 when absent)."
  [row]
  (let [v (:kg-edge/last-verified row)]
    (if (instance? java.util.Date v) (.getTime ^java.util.Date v) 0)))

(m/=> row-millis [:=> [:cat [:maybe :map]] :int])

(defn row-cursor
  "The cursor positioned at `row`."
  [row]
  [(row-millis row) (long (:db/eid row))])

(m/=> row-cursor [:=> [:cat [:map [:db/eid :int]]] [:tuple :int :int]])

(defn in-scope?
  "True when `row` belongs to `scope` (nil = every scope; a collection = any
   of them)."
  [scope row]
  (let [s (:kg-edge/scope row)]
    (cond (nil? scope) true
          (string? scope) (= scope s)
          :else (contains? (set scope) s))))

(m/=> in-scope? [:=> [:cat [:maybe [:or :string [:sequential :string]]] :map] :boolean])

(defn stale-cutoff
  "Millis before which a row is stale."
  [now-millis staleness-days]
  (long (- now-millis (* staleness-days 24 60 60 1000))))

(m/=> stale-cutoff [:=> [:cat :int number?] :int])

(defn decay-candidates
  "Pure: the rows of an index-ordered page decay may touch, and whether the
   walk is over. Rows are cut at the first one verified at or after
   `cutoff` (that row and every later one is fresh, so `:fresh-reached?`),
   then kept when :co-accessed and in `scope`. Answers {:rows [...]
   :consumed [...] :fresh-reached? bool}: :consumed is the stale prefix,
   which the cursor moves over whether or not a row was kept."
  [rows cutoff scope]
  (let [stale (into [] (take-while #(< (row-millis %) cutoff)) rows)]
    {:consumed       stale
     :fresh-reached? (< (count stale) (count rows))
     :rows           (filterv #(and (= :co-accessed (:kg-edge/relation %))
                                    (in-scope? scope %))
                              stale)}))

(m/=> decay-candidates
      [:=> [:cat [:sequential :map] :int [:maybe [:or :string [:sequential :string]]]]
       [:map [:rows [:vector :map]] [:consumed [:vector :map]] [:fresh-reached? :boolean]]])

(defn promotion-candidates
  "Pure: the :co-accessed rows of `scope` at or above `threshold`, in page
   order."
  [rows threshold scope]
  (filterv #(and (= :co-accessed (:kg-edge/relation %))
                 (>= (or (:kg-edge/confidence %) 0.0) threshold)
                 (in-scope? scope %))
           rows))

(m/=> promotion-candidates
      [:=> [:cat [:sequential :map] number? [:maybe [:or :string [:sequential :string]]]]
       [:vector :map]])

(defn take-until-writes
  "Pure: the shortest prefix of `rows` holding `n` rows that satisfy
   `counts?` (all of `rows` when fewer do). The cursor may only move over the
   prefix, so a call stopped by its write limit resumes on the next row."
  [rows counts? n]
  (loop [i 0 hits 0]
    (cond (or (>= hits n) (>= i (count rows))) (subvec (vec rows) 0 i)
          (counts? (nth rows i)) (recur (inc i) (inc hits))
          :else (recur (inc i) hits))))

(m/=> take-until-writes [:=> [:cat [:sequential :map] ifn? nat-int?] [:vector :map]])

(defn progress
  "Pure: the progress keys of a lifecycle report. `pass-total` is the index
   size when the pass began (nil when unknown); remaining is what is left of
   it after `pass-scanned` rows, 0 once the pass is over."
  [{:keys [scanned pass-scanned pass-total done? cursor]}]
  {:scanned   scanned
   :remaining (cond done? 0
                    pass-total (max 0 (- pass-total pass-scanned))
                    :else nil)
   :done?     (boolean done?)
   :cursor    (when-not done? cursor)})

(m/=> progress
      [:=> [:cat [:map [:scanned nat-int?] [:pass-scanned nat-int?]
                  [:pass-total [:maybe nat-int?]] [:done? :boolean] [:cursor Cursor]]]
       [:map [:scanned nat-int?] [:remaining [:maybe nat-int?]] [:done? :boolean] [:cursor Cursor]]])

;; =============================================================================
;; The page driver
;; =============================================================================

(defn walk-pages
  "Walk the index from `cursor` in pages of `page-size` through `read-page`
   ((fn [cursor limit]) -> rows in index order), feeding each page to `step`
   ((fn [acc rows]) -> {:acc acc' :consumed rows' :stop? bool}, where
   :consumed is the page prefix the step dealt with). Stops when a page is
   short (end of index), `step` says :stop?, `max-rows` rows were consumed,
   or `clock` ((fn []) -> millis) passes `max-ms` since the start.

   Answers {:acc :cursor :scanned :end?}: :cursor is the position of the last
   consumed row (the given cursor when none was), :end? true when the index
   ran out or the step stopped for a reason that ends the pass (:end? in the
   step's answer)."
  [{:keys [read-page clock page-size max-rows max-ms cursor acc]} step]
  (let [t0 (clock)]
    (loop [cursor cursor acc acc scanned 0]
      (let [rows (vec (read-page cursor (min page-size (- max-rows scanned))))
            {acc' :acc consumed :consumed stop? :stop? end? :end?} (step acc rows)
            consumed (vec consumed)
            scanned' (+ scanned (count consumed))
            cursor'  (if (seq consumed) (row-cursor (peek consumed)) cursor)
            short?   (< (count rows) (min page-size (- max-rows scanned)))
            whole?   (= (count consumed) (count rows))]
        (cond
          (or end? (and short? whole?))
          {:acc acc' :cursor cursor' :scanned scanned' :end? true}

          (or stop? (not whole?) (>= scanned' max-rows) (>= (- (clock) t0) max-ms))
          {:acc acc' :cursor cursor' :scanned scanned' :end? false}

          :else (recur cursor' acc' scanned'))))))

(m/=> walk-pages
      [:=> [:cat [:map [:read-page ifn?] [:clock ifn?] [:page-size pos-int?]
                  [:max-rows pos-int?] [:max-ms pos-int?] [:cursor Cursor] [:acc :any]]
            ifn?]
       [:map [:acc :any] [:cursor Cursor] [:scanned nat-int?] [:end? :boolean]]])
