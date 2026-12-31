;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.working-memory.activation
  "IActivation: the bundle a ling starts work on a workspace from.

   In order: the card's (or plan's) title and description as :brief, the
   SETTLED entries, then the LIVE entries, both within :max-chars, then the
   KG neighbours of the card 1 or 2 hops out as :refs, then a :cursor that
   covers exactly the entries returned. Activating SUBSCRIBES the caller to
   the ---WORKSPACE--- block from that cursor, so what activation already
   gave is not re-drained and what it left out arrives through the block.

   Deps are ports:
     :store              (fn []) -> IWorkingMemoryStore
     :resolve-workspace  (fn [ws]) -> {:title :description ..} or nil
     :edges              (fn [id]) -> [{:from :to :relation} ..] both directions
     :subscribe!         (fn [caller ws cursor seen]) and :write-count (fn [ws])"
  (:require [clojure.string :as str]
            [hive-spi.working-memory.entry :as entry]
            [hive-spi.working-memory.ports :as ports]
            [malli.core :as m]))

(def default-max-chars "Entry budget when the caller names none." 6000)

(def max-refs "KG neighbours one activation carries." 20)

(def read-factor
  "The store read of one activation is bounded at this many times its
   :max-chars; the budget then picks settled before live within it."
  2)

(def brief-description-chars "Description characters the :brief carries." 1500)

(def entry-id-re #"^\d{14}-[0-9a-f]{8}$")

;; =============================================================================
;; Pure parts
;; =============================================================================

(defn brief
  "The :brief of a workspace from its resolved INFO, or nil."
  [ws {:keys [kind title description]}]
  (when (or title description)
    (let [d (str description)]
      (str (if (= :plan kind) "Plan " "Card ") ws
           (when title (str ": " title))
           (when-not (str/blank? d)
             (str "\n" (if (> (count d) brief-description-chars)
                         (str (subs d 0 brief-description-chars) " ...")
                         d)))))))

(defn order-entries
  "ENTRIES settled first, then live (working before draft), then abandoned;
   newest first inside each group."
  [entries]
  (let [rank {:settled 0 :working 1 :draft 2 :abandoned 3}]
    (sort (fn [a b]
            (let [r (compare (rank (:status a) 9) (rank (:status b) 9))]
              (if (zero? r) (compare (str (:updated b)) (str (:updated a))) r)))
          entries)))

(defn within-budget
  "The prefix of ENTRIES whose summed rendered size fits MAX-CHARS; always at
   least one entry when ENTRIES is not empty (progress, as delta-of)."
  [entries max-chars]
  (loop [more (seq entries) out [] used 0]
    (if-let [e (first more)]
      (let [n (+ used (entry/entry-size e))]
        (if (and (> n max-chars) (seq out))
          out
          (recur (next more) (conj out e) n)))
      out)))

(defn cursor-of
  "The cursor covering exactly ENTRIES."
  [entries]
  (into {} (map (juxt :key :revision)) entries))

(defn- edge-neighbour [id {:keys [from to relation]}]
  (let [other (if (= from id) to from)]
    (when (and (string? other) (re-matches entry-id-re other) (not= other id))
      {:id other :relation (keyword (name (or relation :relates)))})))

(defn neighbours
  "KG neighbours of WS through EDGES-FN, 1 or HOPS (<= 2) out, at most
   `max-refs`, the workspace itself excluded."
  [edges-fn ws hops]
  (let [one (fn [id] (keep #(edge-neighbour id %) (try (edges-fn id) (catch Exception _ nil))))
        h1  (->> (one ws) (map #(assoc % :hops 1)) (reduce (fn [acc r] (if (some #(= (:id r) (:id %)) acc) acc (conj acc r))) []))
        seen (into #{ws} (map :id h1))
        h2  (when (>= hops 2)
              (->> h1
                   (take 10)
                   (mapcat #(one (:id %)))
                   (remove #(seen (:id %)))
                   (reduce (fn [acc r] (if (some #(= (:id r) (:id %)) acc) acc (conj acc r))) [])
                   (map #(assoc % :hops 2))))]
    (vec (take max-refs (concat h1 h2)))))

;; =============================================================================
;; The activator
;; =============================================================================

(defn activate*
  "The Activation of WS through DEPS. OPTS: :max-chars, :hops, :caller."
  [{:keys [store resolve-workspace edges subscribe! write-count]} ws {:keys [max-chars hops caller]}]
  (let [st      (store)
        seen    (when write-count (write-count ws))
        budget  (or max-chars default-max-chars)
        ;; ONE bounded read (review S5): never the whole workspace. What it
        ;; leaves out arrives through the block from the cursor below.
        d       (ports/delta-since st ws nil {:max-chars (* read-factor budget)})
        all     (:entries d)
        visible (remove #(= :abandoned (:status %)) all)
        picked  (vec (within-budget (order-entries visible) budget))
        cursor  (cursor-of picked)
        info    (try (when resolve-workspace (resolve-workspace ws)) (catch Exception _ nil))
        refs    (if edges (neighbours edges ws (or hops 1)) [])]
    (when (and caller subscribe!)
      ;; current with every write only when the read covered every entry
      (subscribe! caller ws cursor (when (and (not (:truncated? d)) (= (count picked) (count all))) seen)))
    (cond-> {:workspace-id ws
             :entries picked
             :refs refs
             :cursor cursor
             :settled (count (filter #(= :settled (:status %)) picked))
             :live (count (filter #(#{:draft :working} (:status %)) picked))
             :more? (or (boolean (:truncated? d)) (< (count picked) (count visible)))}
      (brief ws info) (assoc :brief (brief ws info)))))

(defrecord WorkspaceActivator [deps]
  ports/IActivation
  (activate [_ ws opts]
    ;; the budget is measured with pr-str: never under the caller's print bindings
    (binding [*print-length* nil *print-level* nil]
      (activate* deps ws opts))))

(defn activator
  "An IActivation over DEPS (see the namespace doc)."
  [deps]
  (->WorkspaceActivator deps))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Deps
  [:map
   [:store ifn?]
   [:resolve-workspace {:optional true} [:maybe ifn?]]
   [:edges {:optional true} [:maybe ifn?]]
   [:subscribe! {:optional true} [:maybe ifn?]]
   [:write-count {:optional true} [:maybe ifn?]]])

(m/=> brief [:=> [:cat :string [:maybe :map]] [:maybe :string]])
(m/=> order-entries [:=> [:cat [:sequential :map]] [:sequential :map]])
(m/=> within-budget [:=> [:cat [:sequential :map] pos-int?] [:vector :map]])
(m/=> cursor-of [:=> [:cat [:sequential :map]] ports/Cursor])
(m/=> neighbours [:=> [:cat ifn? :string :int] [:vector :map]])
(m/=> activate* [:=> [:cat Deps :string [:maybe :map]] ports/Activation])
(m/=> activator [:=> [:cat Deps] ports/Activator])
