;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.assay.proposer
  "Logic proposer adapter: hive-assay's IProposer, as a plain fn.

   hive-knowledge takes NO dependency on hive-assay. `propose` has the exact
   shape of `hive-assay.ports/IProposer#propose` minus `this`:
   ProposalContext -> Result<[Levels ...]>. hive-assay adapts it onto its
   port by soft-resolving `hive-knowledge.assay.proposer/propose`.

   ProposalContext (hive-assay :hive-assay/proposal-context, open map):
     :proposal/incumbent    Levels                         required
     :proposal/factors      {factor [level ...]}           required
     :proposal/refuted      #{Levels}   exact match        optional
     :proposal/budget       k, max factors changed         optional, nil = unbounded
     :proposal/limit        max candidates                 optional, default 64
   Extension keys this adapter also reads (absent = empty):
     :proposal/history      [Levels]    already measured
     :proposal/constraints  [constraint]  see hive-knowledge.assay.arm-logic

   Ordering: arms that move an UNEXPLORED factor off the incumbent come first
   (RRSI stall redirect), then by edit distance, then by generation order."
  (:require [clojure.core.logic :as l]
            [hive-dsl.result :as r]
            [hive-knowledge.assay.arm-logic :as al]
            [malli.core :as m]))

(def ^:const default-limit 64)

(defn- valid-domain?
  "An empty factor space is admitted (:hive-assay/proposal-context allows it);
   it yields no candidates, as hive-assay.proposer/enumerate answers []."
  [domain]
  (and (map? domain)
       (every? (fn [[f ls]] (and (keyword? f) (sequential? ls) (seq ls))) domain)))

(defn context->query
  "Project a ProposalContext onto the relation vocabulary, or err."
  [ctx]
  (if-not (map? ctx)
    (r/err :proposer/invalid-context {:reason :not-a-map})
    (let [{:proposal/keys [incumbent factors refuted budget limit history constraints]} ctx]
      (cond
        (not (valid-domain? factors))
        (r/err :proposer/invalid-context {:reason :bad-factors})

        (not (map? incumbent))
        (r/err :proposer/invalid-context {:reason :bad-incumbent})

        (and (some? budget) (not (nat-int? budget)))
        (r/err :proposer/invalid-context {:reason :bad-budget})

        (and (some? limit) (not (pos-int? limit)))
        (r/err :proposer/invalid-context {:reason :bad-limit})

        :else
        (r/ok {:domain      factors
               :incumbent   incumbent
               :refutations (set refuted)
               :budget      budget
               :limit       (or limit default-limit)
               :history     (vec history)
               :constraints (vec constraints)})))))

(defn unexplored-factors
  "Factors of the domain never varied across history (via unexplored-factoro)."
  [{:keys [domain history]}]
  (set (l/run* [f] (al/unexplored-factoro domain (vec history) f))))

(defn- rank
  "Order candidates unexplored-first, then nearest to the incumbent."
  [{:keys [incumbent]} unexplored arms]
  (let [touches? (fn [arm] (boolean (some #(not= (get arm %) (get incumbent %))
                                          unexplored)))]
    (->> arms
         (map-indexed vector)
         (sort-by (fn [[i arm]]
                    [(if (touches? arm) 0 1) (al/distance incumbent arm) i]))
         (mapv second))))

(defn candidates
  "Pure: every candidate arm of a projected query (unranked, unlimited)."
  [query]
  (vec (distinct (l/run* [arm] (al/candidateo query arm)))))

(defn propose
  "IProposer-shaped: ProposalContext -> Result<[Levels ...]>, ranked
   unexplored-first. Total: bad input and relation failures surface as err."
  [ctx]
  (r/let-ok [query (context->query ctx)]
    (try
      (r/ok (vec (take (:limit query)
                       (rank query (unexplored-factors query) (candidates query)))))
      (catch Exception e
        (r/err :proposer/exception {:cause (ex-message e)})))))

(def proposer
  "The adapter described as data, for a host to discover and wire."
  {:proposer/id      :hive-knowledge/logic
   :proposer/propose `propose
   :proposer/summary "core.logic arm-space generator: valid, within budget, not refuted, unexplored-first."})

;; =============================================================================
;; Contracts
;; =============================================================================

(def Query
  "A ProposalContext projected onto the relation vocabulary."
  [:map
   [:domain al/Domain]
   [:incumbent al/Arm]
   [:refutations [:set al/Arm]]
   [:budget [:maybe [:int {:min 0}]]]
   [:limit pos-int?]
   [:history [:vector al/Arm]]
   [:constraints [:vector al/Constraint]]])

(def Err [:map [:error :keyword]])

(m/=> context->query [:=> [:cat :any] [:or [:map [:ok Query]] Err]])
(m/=> unexplored-factors [:=> [:cat [:map [:domain al/Domain] [:history {:optional true} [:maybe [:sequential al/Arm]]]]] [:set :keyword]])
(m/=> candidates [:=> [:cat Query] [:vector al/Arm]])
(m/=> propose [:=> [:cat :any] [:or [:map [:ok [:vector al/Arm]]] Err]])
