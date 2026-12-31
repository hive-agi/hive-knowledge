(ns hive-knowledge.cbc.card-triple-test
  "The kanban card as a Hoare triple {requires} work {establishes}, as an
   extension of the claim machine (card_triple.clj), checked over its
   reachable states."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest is testing]]
            [hive-domain.expr :as expr]
            [hive-domain.mutate]
            [hive-domain.stateful :as stateful]
            [hive-knowledge.cbc.card-triple :as triple]
            [hive-knowledge.cbc.mutant :as mutant]
            [hive-knowledge.kanban.claim-model :as model]))

(def ^:private checked triple/checked)
(def ^:private states (delay (get-in @checked [:reachable :states])))

(def ^:private card-transitions
  (delay (get-in @triple/compiled [:machines triple/machine-id :transitions])))

(def ^:private claim-states
  "The reachable states of the claim machine alone, which carries neither of
   the triple's two fields."
  (delay (set (get-in @model/checked [:reachable :states]))))

(deftest projection-equals-the-claim-machine
  ;; rule C1, conservative extension: the triple adds two fields and changes
  ;; nothing else that can be observed. With requires-met true, removing the two
  ;; fields must land exactly on the claim machine's own reachable set.
  (let [projection (set (map #(dissoc % :requires-met :establishes-evidence)
                             (filter :requires-met @states)))]
    (is (= 1602 (count @claim-states)) "reachable states of the claim machine alone")
    (is (empty? (set/difference projection @claim-states)) "projection minus claim")
    (is (empty? (set/difference @claim-states projection)) "claim minus projection")))

(def ^:private meets-requires [:get [:var :state] :requires-met])

(defn- writes?
  "Does the transition `tr` write status :doing, or write a holder other than
   :none, on any reachable state and any input of its domain? Read from the
   update expressions, not from a list of names."
  [tr reachable]
  (or (when (contains? (:updates tr) :holder)
        (boolean
         (some (fn [state]
                 (some (fn [in]
                         (let [v (expr/evaluate (get-in tr [:updates :holder]) {:state state :input in})]
                           (and (not= :none v) (not= v (:holder state)))))
                       (:input-domain tr)))
               reachable)))
      (when (contains? (:updates tr) :status)
        (boolean
         (some (fn [state]
                 (some (fn [in] (= :doing (expr/evaluate (get-in tr [:updates :status])
                                                         {:state state :input in})))
                       (:input-domain tr)))
               reachable)))))

(defn- guard-contains?
  "Is `conjunct` the guard `guard` itself, or a TOP-LEVEL, un-negated member of
   it? Rule C2 asks for a conjunct, so the guard must be `conjunct` or an
   [:and ...] form carrying it: an occurrence under [:or ...] or under [:not ...],
   and an occurrence nested deeper, do not count."
  [guard conjunct]
  (or (= guard conjunct)
      (and (vector? guard)
           (= :and (first guard))
           (boolean (some #(= conjunct %) (rest guard))))))

(deftest every-writer-of-doing-or-holder-carries-the-guard
  ;; rule C2: the writers are read from the update expressions of the machine
  ;; data, evaluated on the reachable states, so the test does depend on which
  ;; states are reachable; the transition names are never listed by hand
  (let [t @card-transitions
        writers (into (sorted-set)
                      (keep (fn [[id tr]] (when (writes? tr @states) id)) t))]
    (is (= (into (sorted-set)
                 (concat (map #(keyword "claim.move-to-doing" (name %))
                              [:skip :take :keep :steal :reclaim])
                         (map #(keyword "claim.claim" (name %)) [:take :steal :reclaim])))
           writers))
    (doseq [[id tr] t
            :when (writes? tr @states)]
      (is (guard-contains? (:guard tr) meets-requires) (str id)))
    (is (guard-contains? (:guard (get t :claim/move-to-done)) triple/all-evidence))))

(def ^:private owner-in [:get [:var :input] :owner])

(defn- partial-input-probe
  "One partial-input model: `[:not= owner :a]` added to the guard of the single
   transition `transition-id`, and the law `law-key` checked on it. Answers
   [reachable states of the mutant, violations of the law as the model exports
   it, violations of the same law read as :inputs :some]. Neither the premise
   nor the quantifier of the exported law is changed."
  [law-key transition-id]
  (let [mutated (update-vals @card-transitions
                             (fn [tr] (if (= transition-id (:id tr))
                                        (update tr :guard triple/add-conjunct
                                                [:not= owner-in :a])
                                        tr)))
        initial (get-in triple/spec [:machines triple/machine-id :initial])
        states (:states (model/explore {:initial initial :transitions mutated}))
        law (get triple/enabledness-laws law-key)]
    [(count states)
     (count (triple/enabledness-violations {law-key law} mutated states))
     (count (triple/enabledness-violations {law-key (assoc law :inputs :some)}
                                           mutated states))]))

(deftest ^:slow the-every-quantifier-of-an-enabledness-law-is-pinned
  "Rule C3, pinning the quantifier of the laws the model EXPORTS. The exported
   law is checked unchanged (no :inputs is assoc'd, no :premise is narrowed);
   one partial-input model per law, each built by adding [:not= owner :a] to the
   guard of a single transition and explored from scratch. About 20 s measured
   2026-12-04, hence ^:slow: if every exported law were weakened to :some, the
   exported-law column would read 0 and this test would fail."
  (testing "owner-can-always-die, a model that dies only on owner :a"
    (let [[states exported as-some] (partial-input-probe :triple/owner-can-always-die
                                                         :claim/owner-dies)]
      (is (= 2784 states) "reachable states of the mutant")
      (is (= 2784 exported) "the exported law refutes every state of the mutant")
      (is (zero? as-some) "the same law read as :some refutes none")))
  (testing "owner-can-always-go-dark, a model where only owner :a goes dark"
    (let [[states exported as-some] (partial-input-probe :triple/owner-can-always-go-dark
                                                         :claim/owner-goes-dark)]
      (is (= 2874 states) "reachable states of the mutant")
      (is (= 2874 exported) "the exported law refutes every state of the mutant")
      (is (zero? as-some) "the same law read as :some refutes none")))
  (testing "doing-enabled-when-requires-met, owner :a finds no verdict any more"
    (let [[states exported as-some] (partial-input-probe :triple/doing-enabled-when-requires-met
                                                         :claim.move-to-doing/take)]
      (is (= 4878 states) "reachable states of the mutant")
      (is (= 1104 exported) "the exported law refutes the partially enabled states")
      (is (zero? as-some) "the same law read as :some refutes none")))
  (testing "claim-enabled-when-requires-met, owner :a finds no verdict any more"
    (let [[states exported as-some] (partial-input-probe :triple/claim-enabled-when-requires-met
                                                         :claim.claim/take)]
      (is (= 4647 states) "reachable states of the mutant")
      (is (= 960 exported) "the exported law refutes the partially enabled states")
      (is (zero? as-some) "the same law read as :some refutes none"))))

(deftest the-state-gains-requires-met-and-establishes-evidence
  (let [compiled @triple/compiled
        card (get-in compiled [:machines triple/machine-id])]
    (is (= :compiled (get-in compiled [:report :status])))
    (is (= {:requires-met false :establishes-evidence :none}
           (select-keys (get-in triple/spec [:machines triple/machine-id :initial])
                        [:requires-met :establishes-evidence])))
    (is (= (first (:state-domain card)) (get-in triple/spec [:machines triple/machine-id :initial])))
    (is (= 4878 (:states @checked)) "the reachable state count, measured 2026-12-04")
    (is (every? #(and (boolean? (:requires-met %))
                      (#{:none :partial :all} (:establishes-evidence %)))
                @states))))

(deftest the-invariants-hold-and-done-is-reachable-from-every-state
  (is (:ok? @checked))
  (is (empty? (:violations @checked)))
  (is (empty? (:dead-ends @checked)))
  (is (false? (:left-domain? @checked)))
  (is (= #{:triple/never-done-without-evidence :triple/never-claimed-with-unmet-requires}
         (set (filter #(= "triple" (namespace %))
                      (keys (:invariants (stateful/machine (get-in @triple/compiled
                                                                   [:machines triple/machine-id])))))))))

(defn- check-variant [options]
  (model/check-machine (get-in (triple/compile-variant options) [:machines triple/machine-id])))

(defn- violated [checked] (set (map :invariant (:violations checked))))

(deftest ^:slow which-new-fields-may-go-backwards-is-decided-by-the-laws
  "The rejected variants: evidence that stales on a done card, and a
   requirement withdrawn at any time. Takes 30 to 44 s: the two rejected
   variants reach 5049 and 8613 states."

  (testing "evidence that stales on a done card leaves a done card without evidence"
    (let [c (check-variant {:stales-on-done? true})]
      (is (= #{:triple/never-done-without-evidence} (violated c)))
      (is (= [:done :none] ((juxt :status :establishes-evidence)
                            (:state (first (:violations c))))))))
  (testing "a requirement withdrawn at any time leaves a claimed card with unmet requires"
    (let [c (check-variant {:requires-withdrawn? true})]
      (is (= #{:triple/never-claimed-with-unmet-requires} (violated c)))))
  (testing "the chosen model: requires-met is monotone, evidence stales only before done"
    (is (every? (fn [[from tos]] (every? #(or (not (:requires-met from)) (:requires-met %)) tos))
                (get-in @checked [:reachable :edges])))
    (is (some (fn [[from tos]] (some #(and (= :all (:establishes-evidence from))
                                          (= :none (:establishes-evidence %))) tos))
              (get-in @checked [:reachable :edges])))))

(deftest every-enabledness-law-holds-and-no-state-is-stuck
  (is (= 9 (count triple/enabledness-laws)))
  (is (empty? (triple/enabledness-violations triple/enabledness-laws @card-transitions @states)))
  (testing "no terminal state is declared: every reachable state has a successor"
    ;; a done card can always go back to todo or review, an owner can always die
    (is (every? seq (vals (get-in @checked [:reachable :edges]))))
    (is (= (count @states) (count (get-in @checked [:reachable :edges]))))))

(defn- killed-by
  "The laws that refute the variant `options`: invariant violations, the
   enabledness laws its guards break, and done-reachable when a state is stuck
   away from done."
  [options]
  (let [card (get-in (triple/compile-variant options) [:machines triple/machine-id])
        c (model/check-machine card)
        ev (triple/enabledness-violations triple/enabledness-laws (:transitions card)
                                          (get-in c [:reachable :states]))]
    (into (sorted-set) (concat (map :invariant (:violations c)) (map :law ev)
                               (when (seq (:dead-ends c)) [:claim/done-reachable])))))

(defn- in-parallel
  "`(mapv f xs)`, computed on at most four threads, and at most one per
   768 MB of heap (one exploration of about 9500 states holds a few hundred
   MB). Each call is independent (a compile or an exploration of its own
   machine), so the answers are the sequential ones."
  [f xs]
  (let [rt (Runtime/getRuntime)
        width (max 1 (min 4 (.availableProcessors rt)
                          (quot (.maxMemory rt) (* 768 1024 1024))))
        pool (java.util.concurrent.Executors/newFixedThreadPool width)]
    (try
      (mapv deref (.invokeAll pool ^java.util.Collection (mapv (fn [x] (bound-fn [] (f x))) xs)))
      (finally (.shutdown pool)))))

(def ^:private only-requires-ids
  [:claim.move-to-doing/skip :claim.move-to-doing/take :claim.claim/take])

(deftest ^:slow every-defective-twin-of-a-new-guard-is-killed-by-a-named-law
  ;; seven compiles and explorations of 5000 to 9500 states, run side by side
  (let [variants (into [{:requires :drop} {:requires :negate}
                        {:evidence :drop} {:evidence :negate}]
                       (map (fn [id] {:requires :drop :only #{id}}))
                       only-requires-ids)
        killed (zipmap variants (in-parallel killed-by variants))]
    (is (= #{:triple/never-claimed-with-unmet-requires} (killed {:requires :drop})))
    (is (= #{:triple/never-claimed-with-unmet-requires :triple/doing-enabled-when-requires-met
             :triple/claim-enabled-when-requires-met}
           (killed {:requires :negate})))
    (is (= #{:triple/never-done-without-evidence} (killed {:evidence :drop})))
    (is (= #{:triple/never-done-without-evidence :triple/done-enabled-when-evidence-all}
           (killed {:evidence :negate})))
    (testing "each requires-met conjunct the classifier finds needed is killed alone"
      (doseq [id only-requires-ids]
        (is (= #{:triple/never-claimed-with-unmet-requires}
               (killed {:requires :drop :only #{id}}))
            (str id))))))

(defn- classify [id conjunct kind]
  (let [t (assoc (get @card-transitions id) :id id)]
    (:class (mutant/classify-survivor
             (cond-> {:states @states :transition t :kind kind
                      :index (mutant/conjunct-index t conjunct)}
               (= :negate kind) (assoc :explore model/explore
                                       :machine {:initial (first @states)
                                                 :transitions @card-transitions}
                                       :original (:reachable @checked)))))))

(def ^:private requires-met [:get [:var :state] :requires-met])

(deftest the-classifier-table-of-the-new-conjuncts
  ;; drop: about 6 s for nine conjuncts at 4887 states
  (is (= {:claim.move-to-doing/skip :unprotected :claim.move-to-doing/take :unprotected
          :claim.move-to-doing/keep :equivalent :claim.move-to-doing/steal :equivalent
          :claim.move-to-doing/reclaim :equivalent :claim.claim/take :unprotected
          :claim.claim/steal :equivalent :claim.claim/reclaim :equivalent}
         (into {} (map (juxt identity #(classify % requires-met :drop))) triple/requires-guarded)))
  ;; the drop is a different machine here: the guard was `true`, now it is the conjunct
  (is (= :unprotected (classify :claim/move-to-done triple/all-evidence :drop))))

(deftest the-negated-constant-true-guards-are-killed-by-the-enabledness-laws
  ;; the four moves that the claim machine left unprotected (card 7c0f2fb9):
  ;; their guard is `true`, so the meaningful mutant is the guard `false`
  (doseq [[id law] {:claim/move-to-todo :triple/todo-always-enabled
                    :claim/move-to-review :triple/review-always-enabled
                    :claim/owner-dies :triple/owner-can-always-die
                    :claim/owner-goes-dark :triple/owner-can-always-go-dark}]
    (is (= #{law} (set (map :law (triple/enabledness-violations
                                  triple/enabledness-laws
                                  (assoc-in @card-transitions [id :guard] false)
                                  (take 50 @states)))))
        (str id))))

(deftest ^:slow unjustified-guard-conjuncts-of-the-triple-machine
  ;; 68 guard mutants, each explored; the checks run side by side first and
  ;; unjustified reads them back (a mutant not found is checked again)
  (let [machine (get-in @triple/compiled [:machines triple/machine-id])
        mutants (mapv :machine (#'hive-domain.mutate/guard-mutants machine))
        ;; only the verdict is kept: 68 explorations held at once do not fit
        ;; a 2 GB heap
        checks (zipmap mutants (in-parallel #(select-keys (model/check-machine %) [:ok? :refuted?])
                                            mutants))
        found (hive-domain.mutate/unjustified
               machine #(or (get checks %) (model/check-machine %)))
        by-id (group-by :transition found)]
    (is (= 16 (count found)))
    (testing "move-to-done is no longer unjustified: its guard is now the evidence conjunct"
      (is (not (contains? by-id :claim/move-to-done))))
    (testing "the requires-met conjuncts it finds are those the classifier calls equivalent"
      (is (= #{:claim.move-to-doing/keep :claim.move-to-doing/steal :claim.move-to-doing/reclaim
               :claim.claim/steal :claim.claim/reclaim}
             (set (keep #(when (= requires-met (:dropped %)) (:transition %)) found)))))
    (testing "the progress guards of the new transitions: dropping one adds only a self-loop"
      (is (every? by-id [:triple/requirements-met :triple/evidence-arrives :triple/evidence-stales])))))
