(ns hive-knowledge.cbc.mutant
  "Classify a surviving guard mutant as :equivalent or :unprotected (decision
   D10, memory 20261203203425-61637a9c), by the reachable-state form.

   `classify-survivor` is a pure function of data: the reachable states, the
   transition (guard and updates as hive-domain Expr ASTs, input domain), the
   conjunct index and the mutation kind. A drop-mutant needs no exploration:
   its guard is weaker, so if it takes no extra step from any originally
   reachable state the two reachable graphs are equal by induction. The
   evaluator is hive-domain.expr/evaluate, the one the mutation driver and
   `claim-model/explore` use."
  (:require [hive-domain.expr :as expr]))

(defn guard-conjuncts
  "The conjuncts of a guard: the arguments of a top-level :and, else the guard
   itself as the only conjunct."
  [guard]
  (if (and (vector? guard) (= :and (first guard)))
    (vec (rest guard))
    [guard]))

(defn rest-conjuncts
  "The conjuncts of the guard other than the one at `index`."
  [guard index]
  (let [cs (guard-conjuncts guard)]
    (into (subvec cs 0 index) (subvec cs (inc index)))))

(defn- holds? [conjuncts env]
  (every? #(boolean (expr/evaluate % env)) conjuncts))

(defn successor
  "The state `transition` leaves from `state` on `args` (its guard not checked)."
  [{:keys [updates]} state args]
  (let [env {:state state :input args}]
    (merge state (update-vals updates #(expr/evaluate % env)))))

(defn conjunct-index
  "The index of `conjunct` (an Expr, compared by value) in the guard of
   `transition`, or nil."
  [{:keys [guard]} conjunct]
  (first (keep-indexed #(when (= conjunct %2) %1) (guard-conjuncts guard))))

(defn- by-print [coll] (sort-by pr-str coll))

(defn- drop-witness
  "The first (state, args), states sorted by pr-str and args in domain order,
   where the other conjuncts hold and the dropped one fails."
  [{:keys [guard input-domain] :as transition} index states]
  (let [c (nth (guard-conjuncts guard) index)
        others (rest-conjuncts guard index)]
    (first
     (for [state (by-print states)
           args input-domain
           :let [env {:state state :input args}]
           :when (and (holds? others env) (not (expr/evaluate c env)))]
       {:state state :transition (:id transition) :args args
        :successor (successor transition state args)}))))

(defn- mutate-guard
  "The transition with its guard conjunct at `index` negated."
  [{:keys [guard] :as transition} index]
  (let [cs (guard-conjuncts guard)
        cs' (assoc cs index [:not (nth cs index)])]
    (assoc transition :guard (if (= 1 (count cs')) (first cs') (into [:and] cs')))))

(defn- negate-witness
  "The first (state, args) of the original's reachable states where the original
   guard and the negated guard disagree; :taken-by names the side that takes the
   step and :successor is what that side produces."
  [{:keys [guard input-domain] :as transition} mutated states]
  (first
   (for [state (by-print states)
         args input-domain
         :let [env {:state state :input args}
               original? (boolean (expr/evaluate guard env))
               mutant? (boolean (expr/evaluate (:guard mutated) env))]
         :when (not= original? mutant?)]
     {:state state :transition (:id transition) :args args
      :taken-by (if original? :original :mutant)
      :successor (successor transition state args)})))

(defn- graph-witness
  "Negate-mutant: the first edge present in one reachable graph and not in the
   other. `original` and `mutant` are {:states :edges} maps from an exploration."
  [transition original mutant]
  (let [edge-set (fn [{:keys [edges]}]
                   (set (for [[from tos] edges, to tos] [from to])))
        orig-edges (edge-set original)
        mut-edges (edge-set mutant)
        only-mutant (by-print (remove orig-edges mut-edges))
        only-original (by-print (remove mut-edges orig-edges))
        [from to] (or (first only-mutant) (first only-original))]
    (when from
      {:state from :transition (:id transition) :successor to
       :only-in (if (first only-mutant) :mutant :original)})))

(defn guard-redundancy-obligation
  "The obligation that conjunct `index` of the guard of `transition` is
   redundant: forall state, input: Inv AND rest IMPLIES c, as a map in the shape
   of the obligations of hive-domain.proof (:law :kind :status :binders
   :operators :expression), kind :guard-redundancy, status :unproven (no kernel
   is called). `invariants` is a seq of Expr over [:var :state]: the machine's
   invariants (their :expression); `machine` and `binders` name the machine and
   the types of :state and :input. hive-domain 0.2.24 builds no such map itself
   (proof/obligation takes one argument and answered nil for a law), so the map
   is assembled here; the operators come from expr/operators-in."
  [{:keys [machine transition index invariants binders]}]
  (let [conjuncts (guard-conjuncts (:guard transition))
        c (nth conjuncts index)
        hypotheses (into (vec invariants) (rest-conjuncts (:guard transition) index))
        expression [:implies (if (= 1 (count hypotheses)) (first hypotheses) (into [:and] hypotheses)) c]]
    {:law (keyword (namespace (:id transition))
                   (str (name (:id transition)) ".guard-redundant." index))
     :kind :guard-redundancy
     :status :unproven
     :subject [machine (:id transition) index]
     :binders binders
     :operators (expr/operators-in expression)
     :expression expression}))

(defn obligation-holds-everywhere?
  "Evaluate the :expression of an obligation with the Expr evaluator on every
   (state, input) pair; answer the first pair where it is false, else nil."
  [{:keys [expression]} states inputs]
  (first (for [state (by-print states), input inputs
               :when (not (expr/evaluate expression {:state state :input input}))]
           {:state state :args input})))

(defn classify-survivor
  "Classify one surviving guard mutant.
   Argument map:
   - :states      the states reachable by the original machine (a collection)
   - :transition  the compiled transition {:id :guard :updates :input-domain}
   - :index       the conjunct index in the guard
   - :kind        :drop or :negate
   - :explore     (negate only) a fn from a machine-like map {:initial
                  :transitions} to {:states :edges}, and :machine the original
                  such map; the classifier explores the mutant with it
   Answers {:class :equivalent :level :model-checked :bounds {...}} or
   {:class :unprotected :witness {:state :transition :args :successor}}."
  [{:keys [states transition index kind explore machine original]}]
  (let [bounds {:kind kind :transition (:id transition) :index index
                :states (count states) :inputs (count (:input-domain transition))}]
    (case kind
      :drop (let [c (nth (guard-conjuncts (:guard transition)) index)]
              (if-let [w (drop-witness transition index states)]
                {:class :unprotected :witness w}
                (cond-> {:class :equivalent :level :model-checked :bounds bounds}
                  ;; dropping the only conjunct `true` leaves the guard `true`: the
                  ;; mutant is the original machine, not a different one
                  (true? c) (assoc :reason :constant-true-guard))))
      :negate (let [mutated (mutate-guard transition index)
                    mutant-machine (assoc-in machine [:transitions (:id transition)] mutated)
                    ;; the original graph is reused when the caller has it
                    original (or original (explore machine))
                    mutant (explore mutant-machine)
                    graph-diff (graph-witness transition original mutant)]
                (if (and (= (set (:states original)) (set (:states mutant))) (nil? graph-diff))
                  {:class :equivalent :level :model-checked
                   :bounds (assoc bounds :states (count (:states original)))}
                  {:class :unprotected
                   ;; the first originally reachable (state, args) where the original
                   ;; guard and the negated one disagree, and the step the side
                   ;; that is enabled takes there
                   :witness (or (negate-witness transition mutated (:states original))
                                graph-diff)
                   :graph-difference (or graph-diff
                                         {:states-only-in (if (seq (remove (set (:states original))
                                                                           (:states mutant)))
                                                            :mutant :original)})})))))
