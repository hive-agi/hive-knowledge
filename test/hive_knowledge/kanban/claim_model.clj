(ns hive-knowledge.kanban.claim-model
  "The kanban card claim (hive-mcp.tools.kanban.claim `decide` and
   `apply-claim`, driven by kanban.events `move-fx` and `claim-fx`) as a
   hive-domain machine: one card, two unrelated owners :a and :b.
   Abstraction: two owners whose identity is opaque (owner-key aliasing is
   not modelled), and liveness and lineage are inputs, not derived.

   Placement: the FOSS host hive-mcp never names the library hive-domain
   coordinate, so the model lives in hive-knowledge test scope, which already
   carries hive-mcp as a test dependency.

   State:
   - :status           the card's board status
   - :holder           who holds the claim (:none = no claim recorded)
   - :a-live :b-live   each owner's measured liveness; :unmeasurable is the
                       `nil` the code receives when liveness cannot be read
   - :handover         how the current holder got the claim
   - :taken-from       the previous holder when it was taken over
   - :taken-from-liveness  that previous holder's liveness AT the takeover

   An attempt {:owner :steal? :lineage?} is one claim attempt by :owner
   (:none = no owner known). Each verdict of `decide` is its own transition,
   and its guard is the branch of `decide`, so exactly one verdict is enabled
   per state and input. Each exists twice:
   - move-to-doing/<verdict>: the move into `doing` (move-fx) sets the status
     even for :skip and :keep, but a refused claim writes nothing at all;
   - claim/<verdict>: a claim without a move (claim-fx, the agent-spawn path)
     leaves the status, and on a done card forces :skip.

   Findings where the code differs from the design brief are in
   `claim_model_test.clj` and on the kanban card."
  (:require [hive-domain.core :as domain]
            [hive-domain.expr :as expr]
            [hive-domain.stateful :as stateful]
            [hive-knowledge.cbc.indexed-domain :as indexed]))

(def ^:private statuses [:todo :doing :review :done])
(def ^:private owners [:none :a :b])
(def ^:private liveness [:live :dead :unmeasurable])

(def ^:private initial
  {:status :todo :holder :none :a-live :live :b-live :live
   :handover :none :taken-from :none :taken-from-liveness :none
   :last-verdict :none :last-owner :none :last-steal? false :last-lineage? false
   :prev-holder :none :prev-handover :none :prev-status :todo})

(def ^:private status [:get [:var :state] :status])
(def ^:private taken-from [:get [:var :state] :taken-from])
(def ^:private last-verdict [:get [:var :state] :last-verdict])
(def ^:private last-owner [:get [:var :state] :last-owner])
(def ^:private last-steal? [:get [:var :state] :last-steal?])
(def ^:private last-lineage? [:get [:var :state] :last-lineage?])
(def ^:private prev-holder [:get [:var :state] :prev-holder])
(def ^:private prev-handover [:get [:var :state] :prev-handover])
(def ^:private prev-status [:get [:var :state] :prev-status])
(def ^:private holder [:get [:var :state] :holder])
(def ^:private a-live [:get [:var :state] :a-live])
(def ^:private b-live [:get [:var :state] :b-live])
(def ^:private handover [:get [:var :state] :handover])
(def ^:private taken-from-liveness [:get [:var :state] :taken-from-liveness])

(def ^:private owner [:get [:var :input] :owner])
(def ^:private steal? [:get [:var :input] :steal?])
(def ^:private lineage? [:get [:var :input] :lineage?])

;; The liveness of the current holder: what `decide` receives as holder-live?.
(def ^:private holder-live [:if [:= holder :a] a-live b-live])

;; The liveness of the holder the last verdict found. A verdict changes no
;; liveness, and every transition that does resets :last-verdict, so while a
;; verdict is recorded the current liveness is the one it decided on.
(def ^:private prev-holder-live [:if [:= prev-holder :a] a-live b-live])

(def ^:private attempt-inputs
  (vec (for [o owners, s [false true], l [false true]]
         {:owner o :steal? s :lineage? l})))

(def ^:private owner-inputs [{:owner :a} {:owner :b}])
(def ^:private no-input {})

(def ^:private holder-set [:not= holder :none])
(def ^:private owner-known [:not= owner :none])

(defn- verdict-guard
  "The conjuncts of one `decide` branch, in the order the code tests them."
  [verdict {:keys [reclaim-needs-dead?]}]
  (case verdict
    :skip [[:= owner :none]]
    :take [owner-known [:= holder :none]]
    :keep [owner-known holder-set [:or [:= owner holder] lineage?]]
    :steal [owner-known holder-set [:not= owner holder] [:not lineage?] steal?]
    :reclaim (into [owner-known holder-set [:not= owner holder] [:not lineage?] [:not steal?]]
                   (when reclaim-needs-dead? [[:= holder-live :dead]]))
    :refused [owner-known holder-set [:not= owner holder] [:not lineage?] [:not steal?]
              [:not= holder-live :dead]]))

(defn- verdict-updates
  "What `apply-claim` does to the claim and what this model records about it."
  [verdict]
  (case verdict
    (:skip :keep :refused) {}
    :take {:holder owner :handover :take :taken-from :none :taken-from-liveness :none}
    :steal {:holder owner :handover :steal :taken-from holder :taken-from-liveness holder-live}
    :reclaim {:holder owner :handover :reclaim :taken-from holder
              :taken-from-liveness holder-live}))

(def ^:private verdicts [:skip :take :keep :steal :reclaim :refused])

(def ^:private no-verdict
  "What every transition other than a verdict leaves: no verdict recorded."
  {:last-verdict :none :last-owner :none :last-steal? false :last-lineage? false
   :prev-holder :none :prev-handover :none :prev-status :todo})

(defn- record-verdict
  "What a verdict transition records: the verdict, the owner and the holder it
   found, and only those further facts its effect law reads back (the other
   fields stay at their reset value, which keeps the reachable state space
   small). The effect laws then say which verdict fired, on what, and what it
   left behind."
  [verdict]
  (merge no-verdict
         {:last-verdict verdict :last-owner owner :prev-holder holder}
         (case verdict
           :skip {:prev-handover handover :prev-status status}
           :take {}
           :keep {:last-lineage? lineage? :prev-handover handover}
           (:steal :reclaim) {:last-steal? steal? :last-lineage? lineage?}
           :refused {:last-steal? steal? :last-lineage? lineage?
                     :prev-handover handover :prev-status status})))

(defn- transition [id [input values] guard updates]
  {:id id :state :claim/state :input input :input-domain values
   :guard (if (= 1 (count guard)) (first guard) (into [:and] guard))
   :updates updates})

(defn- verdict-transitions
  [options]
  (into {}
        (mapcat
         (fn [verdict]
           (let [guard (verdict-guard verdict options)
                 updates (merge (verdict-updates verdict) (record-verdict verdict))
                 move-id (keyword "claim.move-to-doing" (name verdict))
                 claim-id (keyword "claim.claim" (name verdict))]
             [[move-id
               (transition move-id [:claim/attempt attempt-inputs] guard
                           ;; a refused claim writes nothing: the status stays
                           (if (= :refused verdict) updates (assoc updates :status :doing)))]
              [claim-id
               (transition claim-id [:claim/attempt attempt-inputs]
                           ;; claim-fx on a done card decides :skip whatever the owner
                           (if (= :skip verdict)
                             [[:or [:= owner :none] [:= status :done]]]
                             (into [[:not= status :done]] guard))
                           updates)]])))
        verdicts))

(def ^:private reset-claim
  (merge {:holder :none :handover :none :taken-from :none :taken-from-liveness :none}
         no-verdict))

(defn- invariant [assertion]
  {:kind :invariant :params {:state :claim/state}
   :assert assertion :targets #{:recife}})

(defn- effect-law
  "An effect law: whenever the last transition was `verdict`, all `conjuncts`
   hold. They are written over the recorded attempt (last-owner, last-steal?,
   last-lineage?), the claim the verdict found (prev-*) and the claim it left."
  [verdict & conjuncts]
  (invariant [:implies [:= last-verdict verdict] (into [:and] conjuncts)]))

(def ^:private effect-laws
  "What each verdict requires of the claim it finds and does to it."
  (let [owner-set [:not= last-owner :none]
        held [:not= prev-holder :none]
        foreign [:not= prev-holder last-owner]
        no-lineage [:not last-lineage?]
        keeps-claim [:and [:= holder prev-holder] [:= handover prev-handover]]]
    {:claim/effect-skip
     (effect-law :skip [:or [:= last-owner :none] [:= prev-status :done]] keeps-claim)
     :claim/effect-take
     (effect-law :take owner-set [:= prev-holder :none]
                 [:= holder last-owner] [:= handover :take])
     :claim/effect-keep
     (effect-law :keep owner-set held [:or [:= last-owner prev-holder] last-lineage?]
                 keeps-claim)
     :claim/effect-steal
     (effect-law :steal owner-set held foreign no-lineage last-steal?
                 [:= holder last-owner] [:= handover :steal]
                 [:= taken-from prev-holder] [:= taken-from-liveness prev-holder-live])
     :claim/effect-reclaim
     (effect-law :reclaim owner-set held foreign no-lineage [:not last-steal?]
                 [:= prev-holder-live :dead]
                 [:= holder last-owner] [:= handover :reclaim]
                 [:= taken-from prev-holder] [:= taken-from-liveness :dead])
     ;; a refused claim writes nothing: neither the claim nor the status
     :claim/effect-refused
     (effect-law :refused owner-set held foreign no-lineage [:not last-steal?]
                 [:not= prev-holder-live :dead]
                 keeps-claim [:= status prev-status])
     ;; only a skip may leave a done card
     :claim/effect-not-on-done
     (invariant [:implies [:in last-verdict #{:take :keep :steal :reclaim :refused}]
                 [:not= status :done]])}))

(defn- machine [options]
  {:state :claim/state
   :initial initial
   :invariants (into [:claim/no-silent-takeover :claim/reclaim-only-from-dead
                      :claim/history-matches-holder :claim/done-holds-no-claim]
                     (keys effect-laws))
   :liveness [:claim/done-reachable]
   :transitions
   (merge
    (verdict-transitions options)
    {:claim/move-to-todo (transition :claim/move-to-todo [:claim/no-input [no-input]]
                                     [true] (assoc reset-claim :status :todo))
     :claim/move-to-done (transition :claim/move-to-done [:claim/no-input [no-input]]
                                     [true] (assoc reset-claim :status :done))
     :claim/move-to-review (transition :claim/move-to-review [:claim/no-input [no-input]]
                                       [true] (assoc no-verdict :status :review))
     :claim/owner-dies (transition :claim/owner-dies [:claim/owner-input owner-inputs]
                                   [true]
                                   (assoc no-verdict
                                          :a-live [:if [:= owner :a] :dead a-live]
                                          :b-live [:if [:= owner :b] :dead b-live]))
     :claim/owner-goes-dark (transition :claim/owner-goes-dark [:claim/owner-input owner-inputs]
                                        [true]
                                        (assoc no-verdict
                                               :a-live [:if [:= owner :a] :unmeasurable a-live]
                                               :b-live [:if [:= owner :b] :unmeasurable b-live]))})})

(defn- base-spec [id options]
  {:domain/id id
   :domain/version "0.1.0"
   :types
   (let [enum #(into [:enum] %)]
     {:claim/status (enum statuses)
      :claim/holder (enum owners)
      :claim/liveness (enum liveness)
      :claim/handover [:enum :none :take :steal :reclaim]
      :claim/taken-from [:enum :none :a :b]
      :claim/taken-from-liveness [:enum :none :live :dead :unmeasurable]
      :claim/state
      [:map {:closed true}
       [:status :claim/status]
       [:holder :claim/holder]
       [:a-live :claim/liveness]
       [:b-live :claim/liveness]
       [:handover :claim/handover]
       [:taken-from :claim/taken-from]
       [:taken-from-liveness :claim/taken-from-liveness]
       [:last-verdict [:enum :none :skip :take :keep :steal :reclaim :refused]]
       [:last-owner :claim/holder]
       [:last-steal? :boolean]
       [:last-lineage? :boolean]
       [:prev-holder :claim/holder]
       [:prev-handover :claim/handover]
       [:prev-status :claim/status]]
      :claim/attempt [:map {:closed true}
                      [:owner :claim/holder] [:steal? :boolean] [:lineage? :boolean]]
      :claim/owner-input [:map {:closed true} [:owner [:enum :a :b]]]
      :claim/no-input [:map {:closed true}]})
   :laws
   {;; A takeover from a holder that was live or unreadable at that moment
    ;; is, by construction, a steal the caller asked for.
    :claim/no-silent-takeover
    (invariant [:implies [:in taken-from-liveness #{:live :unmeasurable}]
                [:= handover :steal]])
    :claim/reclaim-only-from-dead
    (invariant [:implies [:= handover :reclaim] [:= taken-from-liveness :dead]])
    :claim/history-matches-holder
    (invariant [:= [:= holder :none] [:= handover :none]])
    ;; The design asked for "status in #{:todo :done} implies no holder". It
    ;; does not hold: claim-fx claims a todo card without moving it. What
    ;; holds is the done half, because claim-fx decides :skip on a done card.
    :claim/done-holds-no-claim
    (invariant [:implies [:= status :done] [:= holder :none]])
    :claim/done-reachable
    {:kind :liveness :params {:state :claim/state}
     :assert [:= status :done] :targets #{:recife}}}
   :machines {:claim/card (machine options)}})

(declare explore*)

(defn explore
  "Breadth-first reachable states of a machine map (declared or compiled), by
   the guards and updates alone: {:states [state ...] :edges {state [next ...]}
   :parent {state previous-state}}. It evaluates the expressions directly, so
   it needs no finite state domain."
  [machine]
  (indexed/with-indexed-domains (explore* machine)))

(defn- explore*
  [{:keys [initial transitions]}]
  (let [successors (fn [state]
                     (vec (distinct
                           (for [[_ {:keys [guard updates input-domain]}] transitions
                                 input input-domain
                                 :let [env {:state state :input input}]
                                 :when (expr/evaluate guard env)]
                             (merge state (update-vals updates #(expr/evaluate % env)))))))]
    (loop [pending [initial] cursor 0 seen #{initial} edges {} parent {}]
      (if (< cursor (count pending))
        (let [state (nth pending cursor)
              next-states (successors state)
              fresh (remove seen next-states)]
          (recur (into pending fresh) (inc cursor) (into seen fresh)
                 (assoc edges state next-states)
                 (into parent (map (fn [s] [s state])) fresh)))
        {:states pending :edges edges :parent parent}))))

(declare check-machine*)

(defn check-machine
  "Check a compiled card machine (the model or a guard mutant of it) the way
   hive-domain.mutate's default checker does, but over hashed states: hive-domain
   0.2.24 scans the state domain linearly for every guard test, which is quadratic
   in the state count and made one check take minutes at 1656 states.
   Same verdicts: an invariant violation, a state from which no goal state is
   reachable, or a move that leaves the state domain refutes the machine.
   Returns {:ok? :refuted? :states n :violations [{:invariant :state :path}]
   :dead-ends [state] :left-domain? bool}; a path is the states from the initial one."
  [compiled-card]
  (indexed/with-indexed-domains (check-machine* compiled-card)))

(defn- check-machine*
  [compiled-card]
  (let [lowered (stateful/machine compiled-card)
        domain-set (set (:state-domain compiled-card))
        {:keys [states edges parent]} (explore (assoc compiled-card :initial ((:init lowered))))
        path-to (fn [state] (vec (reverse (take-while some? (iterate parent state)))))
        left? (boolean (some (fn [[_ next-states]] (some (complement domain-set) next-states)) edges))
        violations (vec (for [state states
                              [id predicate] (:invariants lowered)
                              :when (not (predicate state))]
                          {:invariant id :state state :path (path-to state)}))
        predecessors (reduce-kv (fn [index from tos]
                                  (reduce #(update %1 %2 (fnil conj #{}) from) index tos))
                                {} edges)
        dead-ends (vec (distinct
                        (for [[_ goal?] (:goals lowered)
                              :let [goals (set (filter goal? states))
                                    reach (loop [frontier goals reached goals]
                                            (if (seq frontier)
                                              (let [fresh (remove reached (mapcat predecessors frontier))]
                                                (recur (set fresh) (into reached fresh)))
                                              reached))]
                              state states
                              :when (not (reach state))]
                          state)))
        refuted? (boolean (or left? (seq violations) (seq dead-ends)))]
    {:ok? (not refuted?) :refuted? refuted? :states (count states)
     :violations violations :dead-ends dead-ends :left-domain? left?
     ;; the exploration itself, so that a caller needing the reachable states
     ;; (cbc.mutant) does not explore a second time
     :reachable {:states states :edges edges}}))

(defn- domain-spec
  "The spec with its effect laws. The whole-state type is far over the finite
   domain limit of hive-domain (10000 states), so the machine declares its
   state domain explicitly: exactly the states reachable by its own steps."
  [id options]
  (let [base (base-spec id options)
        card (get-in base [:machines :claim/card])]
    (-> base
        (update :laws merge effect-laws)
        (assoc-in [:machines :claim/card :state-domain] (:states (explore card))))))

(def spec
  "The card-claim model, the guards being the branches of `decide`."
  (domain-spec :claim/v1 {:reclaim-needs-dead? true}))

(def defective-spec
  "The same model, except that reclaim no longer requires a dead holder: a
   live holder's claim is taken over silently."
  (domain-spec :claim/defective-v1 {:reclaim-needs-dead? false}))

(def machine-id :claim/card)

(defn compile-spec [] (indexed/with-indexed-domains (domain/compile-domain spec)))
(defn compile-defective [] (indexed/with-indexed-domains (domain/compile-domain defective-spec)))

(def checked
  "check-machine of the compiled model, computed once and shared by the test
   namespaces; its :reachable :states are the reachable states in BFS order."
  (delay (check-machine (get-in (compile-spec) [:machines machine-id]))))
