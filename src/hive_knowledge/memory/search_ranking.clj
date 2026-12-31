;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.memory.search-ranking
  "The order of an enriched search answer. Pure.

   The store's rows keep the store's order. Rows the enrichment adds follow
   them, except that hits on a compound tag may take the last places of a full
   answer (`reserved-places`).

   Only a second row of the SAME entry is a duplicate. A row carries at most
   120 characters of the entry's first line, and an update often differs from
   the entry it replaces by one word, so no measure on that text tells a copy
   from an update."
  (:require [clojure.string :as str]
            [malli.core :as m]))

(defn distinct-entries
  "ROWS without a second row for the same :id; the first one stays. Rows
   without an :id are all kept."
  [rows]
  (:kept (reduce (fn [{:keys [seen] :as acc} {:keys [id] :as row}]
                   (if (and (some? id) (contains? seen id))
                     acc
                     (-> acc
                         (update :kept conj row)
                         (update :seen conj id))))
                 {:kept [] :seen #{}}
                 rows)))

(defn newest-first
  "IDS sorted from the newest to the oldest. An entry id starts with its
   creation time."
  [ids]
  (vec (sort #(compare %2 %1) ids)))

(defn rank-tag-hits
  "The [id tags] pairs of HITS ({id #{tag}}): more matched tags first, then the
   newer entry."
  [hits]
  (vec (sort (fn [[id-a tags-a] [id-b tags-b]]
               (compare [(count tags-b) id-b] [(count tags-a) id-a]))
             hits)))

(defn compound-tag-hit?
  "True when ROW matched a hyphenated tag, which names a concept of several
   words. A single word is weaker evidence."
  [row]
  (boolean (some #(str/includes? % "-") (:matched-tags row))))

(defn reserved-places
  "How many of the last places of an answer of LIMIT rows a compound-tag hit
   may take from the store: one in five, so the best rows are never displaced."
  [limit]
  (quot limit 5))

(defn order
  "Every candidate row in the order of the answer, before the cut to :limit.
   :store, :tagged and :linked are each already in their own order."
  [{:keys [store tagged linked limit]}]
  (let [{compound true generic false} (group-by compound-tag-hit? tagged)
        [reserved compound] (split-at (reserved-places limit) compound)
        [head tail]         (split-at (- limit (count reserved)) store)]
    (distinct-entries (concat head reserved tail compound generic linked))))

(defn arrange
  "The answer: at most :limit rows of `order`. RERANK, when given, may reorder
   the candidates before the cut."
  ([candidates] (arrange candidates identity))
  ([{:keys [limit] :as candidates} rerank]
   (into [] (take limit) (rerank (order candidates)))))

(def Row
  "A search result row."
  [:map
   [:id {:optional true} [:maybe :string]]
   [:matched-tags {:optional true} [:maybe [:sequential :string]]]])

(def Candidates
  [:map
   [:store [:sequential Row]]
   [:tagged [:sequential Row]]
   [:linked [:sequential Row]]
   [:limit nat-int?]])

(m/=> distinct-entries [:=> [:cat [:sequential Row]] [:vector Row]])
(m/=> newest-first [:=> [:cat [:or [:sequential :string] [:set :string]]] [:vector :string]])
(m/=> rank-tag-hits [:=> [:cat [:map-of :string [:set :string]]]
                     [:vector [:tuple :string [:set :string]]]])
(m/=> compound-tag-hit? [:=> [:cat Row] :boolean])
(m/=> reserved-places [:=> [:cat nat-int?] nat-int?])
(m/=> order [:=> [:cat Candidates] [:vector Row]])
(m/=> arrange [:=> [:cat Candidates] [:vector Row]])
