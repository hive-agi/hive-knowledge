;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.distill.catchup
  "The :kg-emerged catchup block (amendment A5): how many emerged entries
   wait for the hivemind's decision, up to 5 previews, and the verbs that
   decide. One bounded store read per catchup, served through the host's
   block cache.

   The decision verbs exist today, no review gate is involved:
     keep    memory promote id=<id> (one duration tier up; repeat for long),
             then memory edit id=<id> tags=[..without emerged-pending..]
     reject  memory edit id=<id> tags=[.. emerged-rejected ..] (or expire id=<id>)
     ignore  the entry expires with its short duration."
  (:require [clojure.string :as str]
            [hive-knowledge.distill.crystallize :as cz]
            [hive-spi.catchup.registry :as catchup-registry]
            [hive-spi.memory.ports :as ports]
            [hive-spi.memory.registry :as registry]
            [malli.core :as m]))

(def read-limit "Most rows one catchup reads." 50)
(def preview-limit "Most previews the block shows." 5)

(def Preview
  "One pending emerged entry as the block shows it."
  [:map
   [:id :string]
   [:title :string]
   [:type [:maybe :string]]
   [:members nat-int?]
   [:age-days [:maybe nat-int?]]])

(def Block
  "The :kg-emerged block body."
  [:map
   [:pending nat-int?]
   [:pending-at-least? {:optional true} :boolean]
   [:entries [:vector Preview]]
   [:hint :string]])

(def hint
  (str "Clusters the KG found, crystallized into short-lived entries waiting for a decision. "
       "Read: memory get id=<id>. Keep: memory promote id=<id> (repeat up to long), then drop the "
       "emerged-pending tag with memory edit. Reject: memory edit id=<id> tags=[... emerged-rejected] "
       "or memory expire id=<id>. Ignore: it expires on its own."))

(defn- parse-millis
  [x]
  (cond
    (inst? x) (inst-ms x)
    (string? x) (try (.toEpochMilli (java.time.OffsetDateTime/parse x))
                     (catch Exception _
                       (try (.toEpochMilli (.toInstant (java.time.ZonedDateTime/parse x)))
                            (catch Exception _ nil))))
    :else nil))

(defn- member-count
  [entry]
  (or (some #(when-let [[_ n] (re-find #"\((\d+) members\)" %)] (parse-long n))
            [(str (:content entry))])
      0))

(defn entry->preview
  "Pure: the block's preview of an emerged `entry` at `now-ms`."
  [entry now-ms]
  (let [content (str (:content entry))
        title   (first (str/split-lines content))
        created (parse-millis (:created entry))]
    {:id       (str (:id entry))
     :title    (let [t (str/trim (or title ""))]
                 (if (> (count t) 120) (str (subs t 0 120) " …") t))
     :type     (some-> (:type entry) name)
     :members  (member-count entry)
     :age-days (when created (max 0 (quot (- now-ms created) 86400000)))}))

(m/=> entry->preview [:=> [:cat :map :int] Preview])

(defn block-body
  "Pure: the block body from the rows a bounded read answered (`rows`, at
   most `read-limit`), filtered to `project-id` when given, newest first."
  [rows project-id now-ms]
  (let [rows (cond->> (filter #(some #{cz/pending-tag} (map str (:tags %))) rows)
               project-id (filter #(= project-id (:project-id %))))
        newest (sort-by #(- (or (parse-millis (:created %)) 0)) rows)
        n (count rows)]
    (cond-> {:pending n
             :entries (mapv #(entry->preview % now-ms) (take preview-limit newest))
             :hint hint}
      (>= (count (seq rows)) read-limit) (assoc :pending-at-least? true))))

(m/=> block-body [:=> [:cat [:sequential :map] [:maybe :string] :int] Block])

(defn pending-rows
  "Bounded read of entries tagged emerged-pending from `store` (nil = none)."
  [store]
  (if-not store
    []
    (let [rows (ports/query-entries store {:tags [cz/pending-tag] :limit read-limit})]
      (if (sequential? rows) (vec rows) []))))

(m/=> pending-rows [:=> [:cat :any] [:vector :map]])

(def block-cache-policy
  "Host block-cache policy: keyed by project; any memory write tagged
   emerged-pending drops it, the TTL bounds the rest (a promote that strips
   the tag)."
  {:key-by     [:project-id]
   :fresh-ms   (* 60 1000)
   :max-age-ms (* 10 60 1000)
   :drop-tags  #{cz/pending-tag cz/emerged-tag}})

(def block
  "The :kg-emerged catchup block, right after :tool-friction (45)."
  {:block/id    :kg-emerged
   :block/order 46
   :block/cache block-cache-policy
   :block/fn    (fn [ctx]
                  (block-body (pending-rows (when (registry/store-set?) (registry/get-store)))
                              (:project-id ctx)
                              (System/currentTimeMillis)))})

(defn install-block!
  "Register the :kg-emerged block in hive-spi.catchup.registry. Returns its id."
  []
  (catchup-registry/register-block! block)
  (:block/id block))

(m/=> install-block! [:=> [:cat] :keyword])
