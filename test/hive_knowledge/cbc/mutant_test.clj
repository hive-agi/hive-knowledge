(ns hive-knowledge.cbc.mutant-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-domain.stateful :as stateful]
            [hive-knowledge.cbc.mutant :as mutant]
            [hive-knowledge.kanban.claim-model :as model]))

(def ^:private card (delay (get-in (model/compile-spec) [:machines model/machine-id])))

;; one exploration, shared: check-machine hands back the states it visited
(def ^:private checked model/checked)
(def ^:private states (delay (get-in @checked [:reachable :states])))

(defn- transition-of [id] (assoc (get-in @card [:transitions id]) :id id))

(def ^:private not-done [:not= [:get [:var :state] :status] :done])
(def ^:private holder-set [:not= [:get [:var :state] :holder] :none])

(defn- classify-drop [id conjunct]
  (let [t (transition-of id)]
    (mutant/classify-survivor {:states @states :transition t
                               :index (mutant/conjunct-index t conjunct) :kind :drop})))

(defn- invariants-of
  "The Expr of every invariant the machine declares (the laws it names)."
  []
  (let [spec model/spec]
    (mapv #(let [law (get-in spec [:laws %])] (or (:expression law) (:assert law)))
          (get-in spec [:machines model/machine-id :invariants]))))

(defn- obligation-of [id conjunct]
  (let [t (transition-of id)]
    (mutant/guard-redundancy-obligation
     {:machine model/machine-id :transition t :index (mutant/conjunct-index t conjunct)
      :invariants (invariants-of)
      :binders {:state :claim/state :input :claim/attempt}})))

(deftest the-guard-redundancy-obligation-has-the-shape-of-a-proof-obligation
  (let [ob (obligation-of :claim.claim/keep not-done)
        [implication hypotheses conclusion] (:expression ob)
        [and-tag & parts] hypotheses]
    (is (= #{:law :kind :status :binders :operators :expression :subject} (set (keys ob))))
    (is (= :guard-redundancy (:kind ob)))
    (is (= :unproven (:status ob)))
    (is (= [model/machine-id :claim.claim/keep 0] (:subject ob)))
    (is (= {:state :claim/state :input :claim/attempt} (:binders ob)))
    (is (= :implies implication))
    (is (= not-done conclusion))
    (is (= :and and-tag))
    (testing "Inv AND rest: the 11 invariants, then the three other conjuncts of the guard"
      (is (= 14 (count parts)))
      (is (= (invariants-of) (vec (take 11 parts))))
      (is (= (mutant/rest-conjuncts (:guard (transition-of :claim.claim/keep)) 0)
             (vec (drop 11 parts)))))
    (is (every? keyword? (:operators ob)))
    (is (contains? (:operators ob) :implies))))

(deftest the-obligation-of-the-four-status-not-done-conjuncts-is-true-on-all-reachable-states
  ;; each obligation is evaluated once, the four concurrently (about 2 s each)
  (let [ids [:claim.claim/keep :claim.claim/steal :claim.claim/reclaim :claim.claim/refused]
        obligations (mapv #(obligation-of % not-done) ids)
        results (mapv deref (mapv (fn [id ob]
                                    (future (mutant/obligation-holds-everywhere?
                                             ob @states (:input-domain (transition-of id)))))
                                  ids obligations))]
    (doseq [[id ob result] (map vector ids obligations results)]
      (testing id
        (is (= not-done (nth (:expression ob) 2)))
        (is (nil? result))))))

(deftest the-obligation-of-a-needed-conjunct-fails-where-the-classifier-says
  (let [ob (obligation-of :claim.claim/take not-done)
        failure (mutant/obligation-holds-everywhere?
                 ob @states (:input-domain (transition-of :claim.claim/take)))]
    (is (some? failure) "Inv AND rest does not imply status != done for take")
    (is (= :done (:status (:state failure))))))

;; ---------------------------------------------------------------------------
;; the nine survivors of claim_unjustified.edn, classified (golden claim_survivors.edn)
;; ---------------------------------------------------------------------------

(def ^:private golden
  (delay (clojure.edn/read-string (slurp (clojure.java.io/resource "hive_knowledge/kanban/claim_survivors.edn")))))

(def ^:private survivors
  (delay (clojure.edn/read-string (slurp (clojure.java.io/resource "hive_knowledge/kanban/claim_unjustified.edn")))))

(defn- machine-with-initial []
  (assoc @card :initial ((:init (stateful/machine @card)))))

(defn- classify-entry
  "A golden entry for one survivor [transition conjunct]. A droppable conjunct is
   classified as a drop; the guard `true` has nothing left to drop (the mutant is
   the same machine), so its negation, a guard that never fires, is classified.
   A negation the machine's own check refutes is :killed."
  [[id conjunct]]
  (let [t (transition-of id)
        kind (if (true? conjunct) :negate :drop)
        r (mutant/classify-survivor
           {:states @states :transition t :index (mutant/conjunct-index t conjunct) :kind kind
            :machine (machine-with-initial) :explore model/explore
            :original (:reachable @checked)})
        base {:transition id :conjunct conjunct :kind kind :class (:class r)}]
    (cond
      (= :equivalent (:class r)) (assoc base :level (:level r)
                                        :bounds {:states 1602 :inputs 12 :argument-domain :claim/attempt})
      (= :drop kind) (assoc base :witness (:witness r))
      :else (let [k (model/check-machine (assoc-in @card [:transitions id :guard] [:not conjunct]))
                  check {:ok? (:ok? k) :states (:states k) :dead-ends (count (:dead-ends k))
                         :violations (:violations k)}]
              (if (:ok? k)
                (assoc base :witness (select-keys (:witness r) [:state :transition :args :taken-by :successor])
                       :negation-check check)
                (assoc base :class :killed :killed-by :claim/done-reachable :negation-check check))))))

(deftest the-golden-has-one-entry-per-survivor-and-the-expected-classes
  (is (= (set @survivors) (set (map (juxt :transition :conjunct) @golden))))
  (is (= {:equivalent 4 :killed 1 :unprotected 4} (frequencies (map :class @golden))))
  (testing "the four equivalent ones are the status != done conjuncts of the claim transitions"
    (is (= #{:claim.claim/keep :claim.claim/steal :claim.claim/reclaim :claim.claim/refused}
           (set (map :transition (filter #(= :equivalent (:class %)) @golden)))))
    (is (every? #(= :model-checked (:level %)) (filter #(= :equivalent (:class %)) @golden))))
  (testing "each witness is a real step: reachable state, original enabled, negated guard refuses"
    (doseq [{:keys [transition conjunct witness]} (filter #(= :unprotected (:class %)) @golden)
            :let [t (transition-of transition)
                  env {:state (:state witness) :input (:args witness)}]]
      (is (contains? (set @states) (:state witness)))
      (is (true? (boolean (hive-domain.expr/evaluate (:guard t) env))))
      (is (= conjunct (:guard t)))
      (is (= (:successor witness) (mutant/successor t (:state witness) (:args witness)))))))

(deftest the-droppable-survivors-are-classified-as-the-golden-says
  (doseq [entry (filter #(= :drop (:kind %)) @golden)]
    (is (= entry (classify-entry [(:transition entry) (:conjunct entry)])))))

(deftest ^:slow the-negated-true-guards-are-classified-as-the-golden-says
  ;; 5 reachable-graph explorations of mutants and 5 machine checks: about 40 s
  (doseq [entry (filter #(= :negate (:kind %)) @golden)]
    (is (= entry (classify-entry [(:transition entry) (:conjunct entry)]))
        (pr-str (:transition entry)))))

;; ---------------------------------------------------------------------------
;; step 5: a deliberately redundant conjunct, and a needed one removed
;; ---------------------------------------------------------------------------

(deftest a-deliberately-redundant-conjunct-added-to-a-copy-is-equivalent
  (let [redundant [:in [:get [:var :state] :holder] #{:a :b}]  ; implied by holder != none
        t (update (transition-of :claim.claim/keep) :guard conj redundant)
        copy (assoc-in @card [:transitions :claim.claim/keep] t)
        checked-copy (model/check-machine copy)
        r (mutant/classify-survivor
           {:states (get-in checked-copy [:reachable :states]) :transition t
            :index (mutant/conjunct-index t redundant) :kind :drop})]
    (is (= 1602 (:states checked-copy)) "the copy reaches the same states")
    (is (= :equivalent (:class r)))
    (is (= :model-checked (:level r)))))

(deftest removing-a-needed-conjunct-from-the-defective-twin-is-unprotected-and-killed
  ;; the defective twin is the machine without reclaim's `holder is dead` conjunct
  (let [t (transition-of :claim.claim/reclaim)
        needed (last (mutant/guard-conjuncts (:guard t)))
        r (classify-drop :claim.claim/reclaim needed)
        twin (assoc-in @card [:transitions :claim.claim/reclaim :guard]
                       (into [:and] (mutant/rest-conjuncts (:guard t) 6)))
        k (model/check-machine twin)]
    (is (= [:= [:if [:= [:get [:var :state] :holder] :a] [:get [:var :state] :a-live] [:get [:var :state] :b-live]] :dead]
           needed))
    (testing "the classifier names the step the twin takes and the original refuses"
      (is (= :unprotected (:class r)))
      (is (not= :dead (let [s (get-in r [:witness :state])]
                        (if (= :a (:holder s)) (:a-live s) (:b-live s))))))
    (testing "and the laws kill that twin: no-silent-takeover fails"
      (is (false? (:ok? k)))
      (is (contains? (set (map :invariant (:violations k))) :claim/no-silent-takeover)))))

(deftest the-exploration-is-reused-not-repeated
  (is (= 1602 (count @states) (:states @checked))))

(deftest status-not-done-is-redundant-on-the-claim-transitions-with-a-holder
  (doseq [id [:claim.claim/keep :claim.claim/steal :claim.claim/reclaim :claim.claim/refused]]
    (testing id
      (let [r (classify-drop id not-done)]
        (is (= :equivalent (:class r)))
        (is (= :model-checked (:level r)))
        (is (= {:kind :drop :transition id :states 1602 :inputs 12}
               (dissoc (:bounds r) :index)))))))

(deftest a-needed-conjunct-is-unprotected-with-the-first-witness
  (testing "claim.claim/take needs `status != done`: a take on a done card is a real step"
    (let [r (classify-drop :claim.claim/take not-done)
          {:keys [state args successor transition]} (:witness r)]
      (is (= :unprotected (:class r)))
      (is (= :claim.claim/take transition))
      (is (= :done (:status state)))
      (is (= :done (:status successor)) "the mutant takes the claim of a done card")
      (is (not= :none (:holder successor)))
      (is (= {:owner :a :steal? false :lineage? false} args))))
  (testing "the witness is the first one in pr-str order of the states"
    (let [t (transition-of :claim.claim/keep)
          {:keys [witness]} (classify-drop :claim.claim/keep holder-set)]
      (is (= :unprotected (:class (classify-drop :claim.claim/keep holder-set))))
      (is (= :none (:holder (:state witness))))
      (is (not= :done (:status (:state witness))))
      (is (= (:state witness)
             (first (sort-by pr-str (filter #(and (= :none (:holder %))
                                                  (not= :done (:status %)))
                                            @states))))
          "the sorted first state with no holder already has a lineage attempt")
      (is (= (:successor witness) (mutant/successor t (:state witness) (:args witness)))))))

(deftest dropping-the-only-conjunct-true-changes-nothing
  (let [r (classify-drop :claim/move-to-done true)]
    (is (= :equivalent (:class r)))
    (is (= :constant-true-guard (:reason r)))))

(deftest classification-is-a-pure-function-of-its-data
  (let [t (transition-of :claim.claim/take)
        args {:states @states :transition t :index 0 :kind :drop}]
    (is (= (mutant/classify-survivor args) (mutant/classify-survivor args)))
    (is (= (mutant/classify-survivor args)
           (mutant/classify-survivor (update args :states reverse))))))

(deftest negate-mutant-compares-the-two-reachable-graphs
  (let [t (transition-of :claim.claim/keep)
        machine (assoc @card :initial ((:init (stateful/machine @card))))
        r (mutant/classify-survivor {:states @states :transition t :index 0 :kind :negate
                                     :machine machine :explore model/explore})]
    (is (= :unprotected (:class r)))
    (is (contains? #{:mutant :original} (get-in r [:witness :taken-by])))))
