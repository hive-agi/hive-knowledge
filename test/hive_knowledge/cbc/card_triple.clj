(ns hive-knowledge.cbc.card-triple
  "A kanban card as a Hoare triple {requires} work {establishes} (plan CbC kit
   20261203194939-6b7049c4, section D9), as an EXTENSION of the card-claim
   machine of hive-knowledge.kanban.claim-model. That namespace is not edited:
   its public `spec` is data, so this namespace adds two state fields, three
   transitions, conjuncts on existing guards and new laws, and leaves every
   existing law, transition and update as it is.

   State gains:
   - :requires-met          every card or check the card `requires` is established
   - :establishes-evidence  how much of what the card `establishes` has evidence
                            on the current sha: :none, :partial or :all

   Guards added:
   - every move into doing (claim.move-to-doing/<verdict> except :refused, which
     writes nothing) and every claim that writes a holder (claim.claim/take,
     steal, reclaim) needs :requires-met;
   - claim/move-to-done needs :establishes-evidence = :all (it was `true`).

   Transitions added (decision by the model, see the test namespace):
   - triple/requirements-met   false -> true. MONOTONE: a variant in which a
     requirement can be withdrawn at any time violates
     never-claimed-with-unmet-requires, so a withdrawal would have to strip
     the claim and leave doing; that is not modelled (open question).
   - triple/evidence-arrives   :none -> :partial -> :all.
   - triple/evidence-stales    any -> :none (a new sha), only on a card that is
     not done: the unguarded variant violates never-done-without-evidence.
   Moves to todo and to review keep both fields: they are facts about the
   work, not about the card's column.

   Laws are written in the form the coming hive-domain rulings accept: every
   precondition is inside :assert as an implication, no law has a :when.
   Enabledness laws (a move that must stay possible) are data
   {:premise :transitions :inputs}, read as premise implies enabled, checked by
   enabledness-violations over the reachable states against the guards of the
   machine being checked, so a mutant's guard is what is tested."
  (:require [hive-domain.core :as domain]
            [hive-domain.expr :as expr]
            [hive-knowledge.cbc.indexed-domain :as indexed]
            [hive-knowledge.kanban.claim-model :as model]))

(def machine-id :triple/card)

(def ^:private requires-met [:get [:var :state] :requires-met])
(def ^:private evidence [:get [:var :state] :establishes-evidence])
(def ^:private status [:get [:var :state] :status])
(def ^:private holder [:get [:var :state] :holder])

(def ^:private base-card (get-in model/spec [:machines model/machine-id]))

(def ^:private no-verdict
  "The verdict record every non-verdict transition resets (read from the claim
   machine's own move-to-review, minus its status)."
  (dissoc (get-in base-card [:transitions :claim/move-to-review :updates]) :status))

(defn add-conjunct
  "`guard` with conjunct `c` appended; a constant-true guard becomes `c`."
  [guard c]
  (cond (true? guard) c
        (and (vector? guard) (= :and (first guard))) (conj guard c)
        :else [:and guard c]))

(def requires-guarded
  "The transitions that write status doing or write a holder: each gains the
   conjunct :requires-met. claim.move-to-doing/refused writes nothing, and
   claim.claim/skip and claim.claim/keep leave the claim as they find it."
  [:claim.move-to-doing/skip :claim.move-to-doing/take :claim.move-to-doing/keep
   :claim.move-to-doing/steal :claim.move-to-doing/reclaim
   :claim.claim/take :claim.claim/steal :claim.claim/reclaim])

(def evidence-guarded
  "The transitions that write status done: each gains :establishes-evidence = :all."
  [:claim/move-to-done])

(def all-evidence [:= evidence :all])

(defn- triple-transition
  "A triple transition writes ONLY its own field: the history reset the claim
   machine keeps (`no-verdict`) is not merged in, so that a triple step is
   invisible in the claim machine's fields and the projection onto them stays
   the claim machine's own reachable set (rule C1)."
  [id guard updates]
  {:id id :state :claim/state :input :claim/no-input :input-domain [{}]
   :guard guard :updates (select-keys updates [:requires-met :establishes-evidence])})

(defn- new-transitions
  "The transitions that change the two new fields. Options name the variants
   that the decision rejects: `:stales-on-done?` lets a new sha withdraw the
   evidence of a done card; `:requires-withdrawn?` lets a requirement be
   withdrawn at any time."
  [{:keys [stales-on-done? requires-withdrawn?]}]
  (cond-> {:triple/requirements-met
           (triple-transition :triple/requirements-met [:not requires-met] {:requires-met true})
           :triple/evidence-arrives
           (triple-transition :triple/evidence-arrives [:not= evidence :all]
                              {:establishes-evidence [:if [:= evidence :none] :partial :all]})
           :triple/evidence-stales
           (triple-transition :triple/evidence-stales
                              (if stales-on-done?
                                [:not= evidence :none]
                                [:and [:not= status :done] [:not= evidence :none]])
                              {:establishes-evidence :none})}
    requires-withdrawn?
    (assoc :triple/requirements-withdrawn
           (triple-transition :triple/requirements-withdrawn requires-met
                              {:requires-met false}))))

(defn- invariant [assertion]
  {:kind :invariant :params {:state :claim/state} :assert assertion :targets #{:recife}})

(def triple-laws
  "The two safety laws of the triple, as invariants: every precondition is the
   left side of an :implies inside :assert, and no law carries a :when."
  {;; {P} work {Q}: a done card has evidence for everything it establishes
   :triple/never-done-without-evidence
   (invariant [:implies [:= status :done] all-evidence])
   ;; a card is in doing or held only once what it requires is established
   :triple/never-claimed-with-unmet-requires
   (invariant [:implies [:or [:= status :doing] [:not= holder :none]] requires-met])})

(defn- guard-transitions
  "`transitions` with `c` added to the guard of each id in `ids`; with
   `mutation` :drop the conjunct is not added, with :negate [:not c] is."
  [transitions ids c mutation]
  (reduce (fn [ts id]
            (case mutation
              :drop ts
              :negate (update-in ts [id :guard] add-conjunct [:not c])
              (update-in ts [id :guard] add-conjunct c)))
          transitions ids))

(defn- card-machine
  "The claim machine extended by the triple. Options: :requires and :evidence
   (nil, :drop or :negate) mutate the new guards, on every guarded transition
   or only on the ids in the set :only; :stales-on-done? and
   :requires-withdrawn? select the variants the decision rejects."
  [{:keys [requires evidence only] :as options}]
  (let [mutation (fn [m id] (when (or (nil? only) (contains? only id)) m))
        guard-each (fn [transitions ids c m]
                     (reduce #(guard-transitions %1 [%2] c (mutation m %2)) transitions ids))]
    (-> base-card
        (dissoc :state-domain)
        (update :initial assoc :requires-met false :establishes-evidence :none)
        (update :invariants into (keys triple-laws))
        (update :transitions guard-each requires-guarded requires-met requires)
        (update :transitions guard-each evidence-guarded all-evidence evidence)
        (update :transitions merge (new-transitions options)))))

(defn- triple-spec
  "The claim spec with the triple: two state fields, the two laws and the
   extended machine under `machine-id`, its state domain exactly the states
   reachable by its own steps (as claim-model does)."
  [id options]
  (let [card (card-machine options)]
    (-> model/spec
        (assoc :domain/id id)
        (update-in [:types :claim/state] conj
                   [:requires-met :boolean]
                   [:establishes-evidence [:enum :none :partial :all]])
        (update :laws merge triple-laws)
        (assoc :machines {machine-id (assoc card :state-domain
                                            (:states (model/explore card)))}))))

(def spec (triple-spec :triple/v1 {}))

(defn compile-spec [] (indexed/with-indexed-domains (domain/compile-domain spec)))

(defn compile-variant
  "Compile the triple machine with `options` (a mutant or a rejected variant)."
  [options]
  (indexed/with-indexed-domains (domain/compile-domain (triple-spec :triple/variant options))))

(def compiled
  "`compile-spec`, computed once and shared by every reader. One compile is
   minutes without hive-knowledge.cbc.indexed-domain: hive-domain 0.3.2's
   dead-end check explores the 4878 reachable states and tests each guard by a
   linear scan of that state domain. The
   test namespace compiled the spec afresh four times (checked,
   card-transitions and two tests), past the staging gate's 30-minute job,
   so nothing compiles it a second time."
  (delay (compile-spec)))

(def checked
  "check-machine of the compiled triple machine, computed once."
  (delay (model/check-machine (get-in @compiled [:machines machine-id]))))

(defn- ids-of [card-transitions prefix]
  (vec (sort (filter #(= prefix (namespace %)) (keys card-transitions)))))

(def enabledness-laws
  "Moves that must stay possible. They are DATA, a map of
   {:premise :transitions :inputs}, read as \"premise implies enabled\": wherever
   :premise holds on a reachable state, some transition of :transitions is
   enabled, for SOME input or for EVERY input of its domain (:inputs, :some or
   :every). The premise is the left side of that implication, there is no
   :when. hive-domain 0.2.24 has no law kind for enabledness, so
   `enabledness-violations` checks them, against the guards of the machine it
   is given."
  (let [ts (:transitions (card-machine {}))]
    {;; guard requires-met: once requirements are met, every attempt finds a verdict
     :triple/doing-enabled-when-requires-met
     {:premise requires-met :transitions (ids-of ts "claim.move-to-doing") :inputs :every}
     :triple/claim-enabled-when-requires-met
     {:premise requires-met :transitions (ids-of ts "claim.claim") :inputs :every}
     ;; guard establishes-evidence = all: with all evidence the card can be done
     :triple/done-enabled-when-evidence-all
     {:premise all-evidence :transitions [:claim/move-to-done] :inputs :some}
     ;; the new fields can always move forward
     :triple/requirements-can-be-met
     {:premise [:not requires-met] :transitions [:triple/requirements-met] :inputs :some}
     :triple/evidence-can-arrive
     {:premise [:not all-evidence] :transitions [:triple/evidence-arrives] :inputs :some}
     ;; the enabledness of the claim machine that must survive (card 7c0f2fb9)
     :triple/todo-always-enabled
     {:premise true :transitions [:claim/move-to-todo] :inputs :some}
     :triple/review-always-enabled
     {:premise true :transitions [:claim/move-to-review] :inputs :some}
     :triple/owner-can-always-die
     {:premise true :transitions [:claim/owner-dies] :inputs :every}
     :triple/owner-can-always-go-dark
     {:premise true :transitions [:claim/owner-goes-dark] :inputs :every}}))

(defn enabledness-violations
  "Every reachable state of `states` where the premise of an enabledness law
   holds and the move it names is not possible under the guards of
   `card-transitions` (a compiled or declared transition map). For :inputs
   :every, the input domain is the one of the first named transition, and for
   each input some named transition must be enabled. Answers [{:law :state
   :input}], input nil for :some."
  [laws card-transitions states]
  (let [enabled? (fn [id state input]
                   (boolean (expr/evaluate (get-in card-transitions [id :guard])
                                           {:state state :input input})))]
    (vec (for [[law {:keys [premise transitions inputs]}] (sort-by key laws)
               state states
               :when (expr/evaluate premise {:state state :input {}})
               :let [domain (get-in card-transitions [(first transitions) :input-domain])
                     missing (case inputs
                               :some (when-not (some (fn [id]
                                                       (some #(enabled? id state %)
                                                             (get-in card-transitions [id :input-domain])))
                                                     transitions)
                                       [nil])
                               :every (remove (fn [input] (some #(enabled? % state input) transitions))
                                              domain))]
               input missing]
           {:law law :state state :input input}))))
