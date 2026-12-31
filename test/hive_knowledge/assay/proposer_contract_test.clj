(ns hive-knowledge.assay.proposer-contract-test
  "Schema-driven facets for `assay.proposer/context->query`, and a golden
   over `propose` across its validation arms and ranking."
  (:require [hive-knowledge.assay.proposer :as p]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(def ^:private CtxIn
  ;; valid and invalid in each field, so every :reason is reached
  [:map
   [:proposal/incumbent [:or [:map-of [:enum :a :b] [:enum 1 2]] [:enum :not-a-map]]]
   [:proposal/factors [:or [:map-of [:enum :a :b] [:vector {:min 1 :max 2} [:enum 1 2]]]
                       [:enum {} :bad]]]
   [:proposal/budget {:optional true} [:maybe [:enum 0 1 -1]]]
   [:proposal/limit {:optional true} [:maybe [:enum 1 5 0]]]])

(hst/deftrifecta-from-schema context->query-law
  hive-knowledge.assay.proposer/context->query
  {:in          CtxIn
   :out         [:or [:map [:ok p/Query]] p/Err]
   :rel         (fn [ctx out]
                  (let [{:proposal/keys [incumbent factors budget limit]} ctx
                        reason (cond (not (map? factors)) :bad-factors
                                     (not (map? incumbent)) :bad-incumbent
                                     (and (some? budget) (neg? budget)) :bad-budget
                                     (and (some? limit) (not (pos? limit))) :bad-limit)]
                    (if reason
                      (= reason (:reason out))
                      (and (= (get-in out [:ok :limit]) (or limit p/default-limit))
                           (= (get-in out [:ok :domain]) factors)))))
   :golden-path "test/golden/assay/proposer-context-query.edn"
   :num-tests   300})

;; Conformance to hive-assay's IProposer over :hive-assay/proposal-context.
;; hive-knowledge takes no dependency on hive-assay, so the port schema is
;; mirrored here (Levels / FactorSpace / ProposalContext, same bounds) and the
;; reference is a brute-force restatement of hive-assay.proposer/enumerate:
;; the incumbent overlaid with 1..k factors moved to another level, minus the
;; incumbent and exact refutations. Partial and empty incumbents and an empty
;; factor space are all generated.

(def ^:private LevelValue [:or :keyword :boolean :int])
(def ^:private Levels [:map-of {:gen/max 3} :keyword LevelValue])
(def ^:private FactorSpace
  [:map-of {:gen/max 3} :keyword [:vector {:min 1 :gen/max 3} LevelValue]])

(def ^:private ProposalContext
  [:map {:closed false}
   [:proposal/incumbent Levels]
   [:proposal/factors FactorSpace]
   [:proposal/refuted [:set {:gen/max 3} Levels]]
   [:proposal/budget [:int {:min 0 :max 3}]]
   [:proposal/limit {:optional true} [:int {:min 1 :max 64}]]])

(defn- reference-candidates
  "Every candidate hive-assay.proposer/enumerate admits, as a set."
  [{:proposal/keys [incumbent factors refuted budget]}]
  (let [edits (reduce (fn [acc [f ls]]
                        (into acc
                              (for [e acc
                                    v (distinct ls)
                                    :when (not= v (get incumbent f))]
                                (assoc e f v))))
                      [{}]
                      factors)]
    (set (for [e edits
               :when (<= 1 (count e) budget)
               :let [cand (merge incumbent e)]
               :when (and (not= cand incumbent)
                          (not (contains? (set refuted) cand)))]
           cand))))

(hst/deftrifecta-from-schema propose-conforms-to-enumerate
  hive-knowledge.assay.proposer/propose
  {:in          ProposalContext
   :out         [:map [:ok [:vector Levels]]]
   ;; same candidate SET as enumerate, modulo order and limit
   :rel         (fn [ctx out]
                  (let [want (reference-candidates ctx)
                        got  (:ok out)
                        n    (min (count want) (or (:proposal/limit ctx) p/default-limit))]
                    (and (vector? got)
                         (= n (count got))
                         (= (count got) (count (distinct got)))
                         (every? want got))))
   :golden-path "test/golden/assay/proposer-conforms-to-enumerate.edn"
   :num-tests   300})

(deftest-golden propose-golden
  "test/golden/assay/proposer-propose.edn"
  (let [ctx {:proposal/incumbent {:schema :full :carto :off}
             :proposal/factors {:schema [:full :compact] :carto [:off :on]}}]
    {:ranked      (p/propose ctx)
     :history     (p/propose (assoc ctx :proposal/history [{:schema :compact :carto :off}]))
     :budget-1    (p/propose (assoc ctx :proposal/budget 1 :proposal/limit 1))
     :not-a-map   (p/propose 3)
     :unexplored  (vec (sort (p/unexplored-factors {:domain {:a [1 2] :b [1]} :history [{:a 1} {:a 2}]})))
     :candidates  (count (p/candidates {:domain {:a [1 2]} :incumbent {:a 1} :refutations #{}
                                        :budget nil :limit 4 :history [] :constraints []}))}))
