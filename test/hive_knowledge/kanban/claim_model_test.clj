(ns hive-knowledge.kanban.claim-model-test
  "The card-claim machine (claim_model.clj) checked over its reachable states,
   and bound to hive-mcp's real `decide` / `apply-claim` / `move-fx` /
   `claim-fx` by conformance: for every reachable state and attempt input the
   code and the model's step agree.

   What the conformance compares of a handler's effect map: the facade commit
   (status and holder), the whole :kanban/claim-refused payload, and what a
   move announces besides the commit (:kanban/track-movement,
   :kanban/notify-done, :kanban/archive-external; see `effect-beyond-payload`).
   Its limit: :kanban/temporal-record is NOT compared. Its payload is the old
   and new status the movement record already pins, and whether an audit row
   is written at all is the business of the transition code, not the claim's.

   Owner identity is pinned through three owner tables (`owner-tables`), one
   per hazard of owner-key: the model has two owners, and one pair of ids
   cannot carry all three hazards."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-domain.expr :as expr]
            [hive-domain.mutate :as mutate]
            [hive-domain.stateful :as stateful]
            [hive-domain.transition :as transition]
            [hive-knowledge.kanban.claim-model :as model]
            [hive-mcp.tools.kanban.claim :as claim]
            [hive-mcp.tools.kanban.events :as events]
            [hive-test.stateful :as check]))

(def ^:private compiled (delay (model/compile-spec)))
(def ^:private compiled-defective (delay (model/compile-defective)))

(defn- card [c] (get-in c [:machines model/machine-id]))

(def ^:private exploration-opts {:max-states 100000 :max-depth 100})

(def ^:private lowered (delay (stateful/machine (card @compiled))))

;; hive-test.stateful/check scans the state domain linearly per guard test, which
;; is quadratic: minutes at 1602 states. model/check-machine is the same check
;; over hashed states (invariants, goals, moves leaving the domain).
(def ^:private checked model/checked)

(def ^:private checked-defective
  (delay (model/check-machine (card @compiled-defective))))

(def ^:private reachable
  "Every reachable state of the correct machine, in BFS order."
  (delay (vec (get-in @checked [:reachable :states]))))

(def ^:private claim-fields [:status :holder :a-live :b-live :handover :taken-from
                             :taken-from-liveness])

(def ^:private attempts
  (get-in (card @compiled) [:transitions :claim.move-to-doing/take :input-domain]))

(def ^:private verdicts [:skip :take :keep :steal :reclaim :refused])

(defn- transition-of [id] (get-in (card @compiled) [:transitions id]))

(defn- verdict-id [path verdict] (keyword (str "claim." path) (name verdict)))

(defn- guard-holds? [id state input]
  ;; Reachable states lie in the machine's finite domain by construction, so
  ;; the guard is evaluated directly instead of scanning the 5184-state domain.
  (boolean (expr/evaluate (:guard (transition-of id)) {:state state :input input})))

(defn- enabled-verdicts [path state input]
  (filterv #(guard-holds? (verdict-id path %) state input) verdicts))

;; ---------------------------------------------------------------------------
;; 1-2: the invariants over the reachable states, and the defective twin
;; ---------------------------------------------------------------------------

(deftest the-model-compiles-and-its-invariants-hold-on-every-reachable-state
  (is (= :compiled (get-in @compiled [:report :status])))
  (is (= #{:claim/no-silent-takeover :claim/reclaim-only-from-dead
           :claim/history-matches-holder :claim/done-holds-no-claim
           :claim/effect-skip :claim/effect-take :claim/effect-keep :claim/effect-steal
           :claim/effect-reclaim :claim/effect-refused :claim/effect-not-on-done
           ;; added to every lowered machine by hive-domain, not declared here:
           ;; no-undeclared-dead-end since 0.3.x, no-domain-exit since 0.4.x
           :hive-domain/no-undeclared-dead-end :hive-domain/no-domain-exit}
         (set (keys (:invariants @lowered)))))
  (is (= #{:claim/done-reachable} (set (keys (:goals @lowered)))))
  (is (:ok? @checked))
  (is (false? (:left-domain? @checked)))
  (is (empty? (:violations @checked)))
  (is (empty? (:dead-ends @checked)) "a done card is reachable from every reachable state")
  (is (= 1602 (:states @checked)))
  (is (= 1602 (count @reachable))))

(deftest a-claim-on-a-todo-card-is-reachable-so-todo-holds-no-claim-does-not-hold
  ;; The design asked for "status todo or done implies no holder". claim-fx
  ;; claims a card without moving it, so the todo half is false; the done half
  ;; (claim-fx forces :skip on a done card) is the invariant the model carries.
  (let [witness (some #(when (and (= :todo (:status %)) (not= :none (:holder %))) %) @reachable)]
    (is (some? witness))
    (is (every? #(or (not= :done (:status %)) (= :none (:holder %))) @reachable))))

(deftest the-defective-twin-yields-a-counterexample-for-no-silent-takeover
  (let [violations (:violations @checked-defective)
        silent (filter #(= :claim/no-silent-takeover (:invariant %)) violations)]
    (is (false? (:ok? @checked-defective)))
    (is (seq silent))
    ;; a path is the states from the initial one to the violating state
    (is (every? (comp seq :path) violations))
    (let [{:keys [state path]} (first silent)]
      (is (#{:live :unmeasurable} (:taken-from-liveness state)))
      (is (not= :steal (:handover state)))
      (is (= :reclaim (:handover state)))
      (is (= state (peek path)))
      (is (= :reclaim (:last-verdict state))))
    (is (= #{:claim/no-silent-takeover :claim/reclaim-only-from-dead :claim/effect-reclaim}
           (set (map :invariant violations))))
    (is (= 2204 (:states @checked-defective)))))

;; ---------------------------------------------------------------------------
;; 3: determinism: each attempt selects exactly one verdict
;; ---------------------------------------------------------------------------

(deftest exactly-one-verdict-is-enabled-for-every-reachable-state-and-attempt
  (is (= 12 (count attempts)))
  (doseq [path ["move-to-doing" "claim"]
          state @reachable
          input attempts]
    (is (= 1 (count (enabled-verdicts path state input)))
        (pr-str [path state input (enabled-verdicts path state input)]))))

;; ---------------------------------------------------------------------------
;; 4: conformance with the real code
;; ---------------------------------------------------------------------------

;; The owner tables. The model has two owners, :a and :b; the ids they are held
;; and attempt under are bound per table, each table pinning one hazard of
;; owner-key (hive-mcp.tools.kanban.claim), so that one wrong key shows up as
;; a disagreement:
;; - :coordinators: two DIFFERENT coordinator sessions whose attempts carry the
;;   "-hive" lane suffix. A raw string comparison fails on the suffix, and a
;;   key folding every coordinator into one owner merges :a with :b.
;; - :letter-case: two ids that differ only in letter case. A case-insensitive
;;   key merges them; the real one does not.
;; - :dashed: two dashed non-coordinator ids with the same first dash segment.
;;   A key cutting at the first dash merges them; the real one does not.
;; More model owners would carry all three at once, but every owner multiplies
;; the reachable states (five owners did not finish checking in minutes).
(def ^:private owner-tables
  {:coordinators {:held {:a "coordinator:7" :b "coordinator:8"}
                  :attempt {:a "coordinator:7-hive" :b "coordinator:8-hive"}}
   :letter-case {:held {:a "ling-c" :b "LING-C"} :attempt {:a "ling-c" :b "LING-C"}}
   :dashed {:held {:a "ling-c" :b "ling-e"} :attempt {:a "ling-c" :b "ling-e"}}})

(def ^:private ^:dynamic *owner-table*
  "The owner table in force. `future` conveys it to `over-chunks`' threads."
  :coordinators)

(defn- owner-id
  "The owner id a claim held by a model owner is recorded under."
  [owner]
  (get-in owner-tables [*owner-table* :held owner]))

(defn- attempt-id
  "The owner id a model owner attempts a claim with."
  [owner]
  (get-in owner-tables [*owner-table* :attempt owner]))

(defn- id-owner
  "The model owner a recorded owner id names, else :none. Strict: a claim
   recorded under the raw attempt id (\"coordinator:7-hive\") reads as no holder."
  [id]
  (or (some (fn [[owner held]] (when (= held id) owner))
            (get-in owner-tables [*owner-table* :held]))
      :none))
(def ^:private status-text {:todo "todo" :doing "doing" :review "review" :done "done"})
(def ^:private liveness-flag {:live true :dead false :unmeasurable nil})

(defn- holder-liveness [{:keys [holder a-live b-live]}]
  (case holder :a a-live :b b-live :none a-live))

(defn- content-of [{:keys [status holder]}]
  (cond-> {:task-type "kanban" :status (status-text status) :title "card"}
    (not= :none holder) (assoc :claim {:owner (owner-id holder) :since "t0"})))

(defn- entry-of [state]
  (let [content (content-of state)]
    {:id "card" :content content
     :tags ["kanban" (:status content) "priority-medium" "scope:project:p"]}))

(defn- ctx-of [state {:keys [lineage?]}]
  {:holder-live? (liveness-flag (holder-liveness state)) :same-lineage? lineage?})

(defn- decide-of [state {:keys [owner steal?] :as input}]
  (claim/decide (merge (ctx-of state input)
                       {:claim (claim/claim-of (content-of state))
                        :owner (attempt-id owner)
                        :steal? steal?})))

(defn- verdict-name [verdict]
  (if (claim/refused? verdict) :refused verdict))

(defn- refusal-of
  "The refusal `decide` answers on `state`: the holder's owner id and its since."
  [state]
  {:refused true :holder (owner-id (:holder state)) :since "t0"})

(defn- effect-beyond-payload
  "The effect map's keys other than the facade commit and the refusal payload,
   projected to the part a claim is answerable for. They are what a claim DOES
   besides leaving a holder behind, so a handler that writes the right holder
   and still announces the wrong completion — or a movement that did not
   happen — is caught: :kanban/track-movement (a real transition, with its
   from and to), :kanban/notify-done and :kanban/archive-external (both a
   move INTO done, and both carrying the POST-transition entry, whose status
   is the completion they announce).

   :kanban/temporal-record is left out on purpose: its payload is the old and
   new status, which the movement key already pins, and whether an audit row
   is written at all is `transitions`' business rather than the claim's."
  [effects]
  (let [movement (:kanban/track-movement effects)
        done     (:kanban/notify-done effects)
        archive  (:kanban/archive-external effects)]
    (not-empty
     (cond-> {}
       movement (assoc :kanban/track-movement
                       (select-keys movement [:task-id :from :to :project-id]))
       done (assoc :kanban/notify-done
                   {:task-id (:task-id done)
                    :entry-status (get-in done [:entry :content :status])})
       archive (assoc :kanban/archive-external {:task-id (:task-id archive)})))))

(defn- real-result
  "What hive-mcp's event handlers leave of a card: {:status :holder :beyond},
   the last being `effect-beyond-payload`, or for a refused claim the whole
   :kanban/claim-refused payload (holder, since, task-id)."
  [effects]
  (if-let [fx (:kanban/facade-update effects)]
    (let [content (get-in fx [:payload :content])]
      {:status (some (fn [[k v]] (when (= v (:status content)) k)) status-text)
       :holder (id-owner (:owner (claim/claim-of content)))
       :beyond (effect-beyond-payload effects)})
    (or (:kanban/claim-refused effects) {:no-effect effects})))

(defn- model-result [prior next-state]
  (if (= prior next-state) :unchanged (select-keys next-state [:status :holder])))

(defn- real-move [state new-status {:keys [owner steal?] :as input}]
  (real-result
   (events/move-fx {:kanban/entry (entry-of state) :kanban/project-id "p"
                    :kanban/claim-ctx (ctx-of state input)}
                   [:kanban/move {:task-id "card" :new-status new-status
                                  :owner (attempt-id owner) :steal-claim? steal?}])))

(defn- real-claim [state {:keys [owner steal?] :as input}]
  (real-result
   (events/claim-fx {:kanban/entry (entry-of state) :kanban/claim-ctx (ctx-of state input)}
                    [:kanban/claim {:task-id "card" :owner (attempt-id owner)
                                    :steal-claim? steal?}])))

(defn- model-step [id state input]
  (transition/step (transition-of id) state input))

(defn- expected-projection [state next-state]
  (if (= state next-state)
    {:status (:status state) :holder (:holder state)}
    (select-keys next-state [:status :holder])))

(defn- mismatch
  "nil when `expected` equals `actual`, else the disagreement as data."
  [check expected actual context]
  (when (not= expected actual)
    {:check check :expected expected :actual actual :context context}))

(defn- decide-case
  "`decide` names the enabled verdict (a refusal as the whole map), and
   `apply-claim` leaves the holder the model step predicts."
  [path new-status state input]
  (let [[verdict-key] (enabled-verdicts path state input)
        verdict (decide-of state input)
        context [path state input]
        next-state (model-step (verdict-id path verdict-key) state input)
        content (content-of state)
        applied (claim/apply-claim content new-status verdict
                                   (claim/owner-key (attempt-id (:owner input))) "t1")
        holder (id-owner (:owner (claim/claim-of applied)))]
    (keep identity
          [(mismatch :decide (if (= :refused verdict-key) (refusal-of state) verdict-key)
                     verdict context)
           (mismatch :model-step-defined true (some? next-state) context)
           (mismatch :apply-claim-holder (:holder next-state) holder context)
           (when (#{:take :steal :reclaim} verdict-key)
             (mismatch :apply-claim-since "t1" (:since (claim/claim-of applied)) context))
           (when (#{:keep :skip} verdict-key)
             (mismatch :apply-claim-untouched content applied context))])))

(defn- over-chunks
  "(f states) computed on 4 chunks of the states at once (4 threads), the
   failures concatenated in state order. A with-redefs around the call is seen
   by every chunk: it changes the root binding."
  [f states]
  (let [size (max 1 (quot (+ (count states) 3) 4))]
    (into [] cat (mapv deref (mapv #(future (f %)) (partition-all size states))))))

(defn- decide-failures
  "Every disagreement of `decide` and `apply-claim` with the model on `states`.
   claim-fx decides :skip on a done card before decide is asked."
  [states]
  (vec (for [[path new-status] [["move-to-doing" "doing"] ["claim" nil]]
             state states
             input attempts
             :when (not (and (= "claim" path) (= :done (:status state))))
             failure (decide-case path new-status state input)]
         failure)))

(defn- expected-beyond
  "What the model says a handler announces beyond the card payload: a movement
   only where the status really changes, the two completion hooks only on a
   move INTO done. A claim moves nothing, so it announces nothing."
  [state new-status]
  (let [status-fn status-text
        from (:status state)
        to (keyword (name new-status))
        moved? (not= from to)]
    (not-empty
     (cond-> {}
       moved? (assoc :kanban/track-movement
                     {:task-id "card" :from (status-fn from)
                      :to (status-fn to) :project-id "p"})
       (and moved? (= :done to))
       (assoc :kanban/notify-done {:task-id "card" :entry-status "done"}
              :kanban/archive-external {:task-id "card"})))))

(defn- expected-effect
  "What the model says a handler leaves: {:status :holder :beyond}, or the
   refusal payload with the card's task id."
  [path state input]
  (let [[verdict-key] (enabled-verdicts path state input)]
    (if (= :refused verdict-key)
      (assoc (refusal-of state) :task-id "card")
      (let [next (model-step (verdict-id path verdict-key) state input)]
        (assoc (select-keys next [:status :holder])
               :beyond (expected-beyond state (:status next)))))))

(defn- effect-failures
  "Every disagreement of move-fx (into doing) and claim-fx with the model on `states`."
  [states]
  (vec (for [state states
             input attempts
             failure [(mismatch :move-fx (expected-effect "move-to-doing" state input)
                                (real-move state "doing" input) [:move state input])
                      (mismatch :claim-fx (expected-effect "claim" state input)
                                (real-claim state input) [:claim state input])]
             :when failure]
         failure)))

(defn- other-move-failures
  "Every disagreement of move-fx into todo, done and review with the model on
   `states`: todo and done strip the claim, review keeps it. The effect beyond
   the payload is compared too, which is where the two completion hooks on a
   move INTO done (notify-done, archive-external) and the movement record are
   pinned: a handler emitting them on a move that is not a transition, or
   omitting them on one that is, fails here."
  [states]
  (let [input {:owner :a :steal? false :lineage? false}]
    (vec (for [state states
               [id new-status] [[:claim/move-to-todo "todo"] [:claim/move-to-done "done"]
                                [:claim/move-to-review "review"]]
               :let [next (model-step id state {})
                     predicted (assoc (select-keys next [:status :holder])
                                      :beyond (expected-beyond state (:status next)))
                     designed (if (= "review" new-status)
                                {:status :review :holder (:holder state)
                                 :beyond (expected-beyond state :review)}
                                {:status (keyword new-status) :holder :none
                                 :beyond (expected-beyond state (keyword new-status))})]
               failure [(mismatch :model-move designed predicted [id state])
                        (mismatch :move-fx predicted (real-move state new-status input) [id state])]
               :when failure]
           failure))))

(defn- conformance-failures
  "Every disagreement between hive-mcp's claim code and the model on `states`,
   as data. Empty when they conform."
  [states]
  (into [] (mapcat #(over-chunks % states))
        [decide-failures effect-failures other-move-failures]))

(defn- failure-message
  "A failing assertion's message: how many disagreements there are, then the
   first three. The count is what says whether one case or the whole model
   disagrees; the sample is what says which. A wrong implementation is named
   in front of both."
  ([failures] (failure-message nil failures))
  ([label failures]
   (pr-str (cond-> {:failure-count (count failures)
                    :first-failures (take 3 failures)}
            label (assoc :wrong-implementation label)))))

(deftest decide-names-the-enabled-transition-and-apply-claim-leaves-the-predicted-holder
  ;; a refusal is compared whole: {:refused true :holder <owner id> :since "t0"}
  (let [failures (over-chunks decide-failures @reachable)]
    (is (empty? failures) (failure-message failures))))

(deftest move-fx-and-claim-fx-agree-with-the-model-step
  ;; a refused claim's effect is the whole :kanban/claim-refused payload, task id included
  (let [failures (over-chunks effect-failures @reachable)]
    (is (empty? failures) (failure-message failures))))

(deftest a-refused-claim-changes-nothing-in-the-model
  (doseq [state @reachable
          input attempts
          path ["move-to-doing" "claim"]
          :when (= [:refused] (enabled-verdicts path state input))]
    ;; the claim fields stay; only the verdict record (:last-verdict, :prev-*) is written
    (is (= (select-keys state claim-fields)
           (select-keys (model-step (verdict-id path :refused) state input) claim-fields)))))

(deftest the-other-moves-agree-with-the-model-step
  (let [failures (over-chunks other-move-failures @reachable)]
    (is (empty? failures) (failure-message failures))))

(def ^:private wrong-owner-keys
  "Three wrong `owner-key`s, each with the hazard the real one avoids and the
   owner table (`owner-tables`) whose ids expose it: `decide` keys both the
   owner and the holder through one of these in place of `claim/owner-key`.
   Each is the real owner-key followed by its one corruption, so it still folds
   a coordinator's lane suffix and fails ONLY on its own hazard: on the old
   owner table (coordinator:7 and ling-b) all three passed with 0 failures."
  {:fold-all-coordinators
   {:why "reads every coordinator lane as one owner: a claim held by
          coordinator:7 is coordinator:8's, so :a and :b merge"
    :table :coordinators
    :key (fn [id] (let [k (claim/owner-key id)]
                    (if (some-> k (str/starts-with? "coordinator:")) "coordinator" k)))}
   :case-insensitive
   {:why "lower-cases the id: a claim held by ling-c is LING-C's"
    :table :letter-case
    :key (fn [id] (some-> (claim/owner-key id) str/lower-case))}
   :strip-after-first-dash
   {:why "cuts the id at its first dash: a claim held by ling-c is ling-e's"
    :table :dashed
    :key (fn [id] (some-> (claim/owner-key id) (str/split #"-" 2) first))}})

(defn- wrong-decide
  "`decide` with one known defect: :raw-owners compares owner strings without
   owner-key, a `wrong-owner-keys` entry keys both sides through a wrong owner
   key, :reclaim-before-steal tests a dead holder before steal?,
   :unmeasurable-is-dead reclaims from a nil liveness, :ignore-lineage keeps
   only for the same owner, :keep-as-take answers :take instead of :keep."
  [defect]
  (fn [{:keys [claim owner steal? holder-live? same-lineage?]}]
    (let [key-of (or (:key (get wrong-owner-keys defect))
                     (if (= :raw-owners defect) identity claim/owner-key))
          owner (key-of owner)
          holder (key-of (:owner claim))
          dead? (if (= :unmeasurable-is-dead defect) (not holder-live?) (false? holder-live?))
          keep? (or (= owner holder) (and same-lineage? (not= :ignore-lineage defect)))
          refusal {:refused true :holder (:owner claim) :since (:since claim)}]
      (cond
        (nil? owner) :skip
        (nil? holder) :take
        keep? (if (= :keep-as-take defect) :take :keep)
        (and (= :reclaim-before-steal defect) dead?) :reclaim
        steal? :steal
        dead? :reclaim
        :else refusal))))

(defn- wrong-implementations
  "Each known wrong implementation of the claim code, as var redefinitions."
  []
  (let [decide claim/decide
        apply-claim claim/apply-claim
        move-fx events/move-fx]
    {:refusal-without-payload
     {#'claim/decide (fn [m] (let [v (decide m)] (if (claim/refused? v) {:refused true} v)))}
     :raw-owners {#'claim/decide (wrong-decide :raw-owners)}
     :fold-all-coordinators {#'claim/decide (wrong-decide :fold-all-coordinators)}
     :case-insensitive {#'claim/decide (wrong-decide :case-insensitive)}
     :strip-after-first-dash {#'claim/decide (wrong-decide :strip-after-first-dash)}
     :reclaim-before-steal {#'claim/decide (wrong-decide :reclaim-before-steal)}
     :unmeasurable-is-dead {#'claim/decide (wrong-decide :unmeasurable-is-dead)}
     :ignore-lineage {#'claim/decide (wrong-decide :ignore-lineage)}
     :keep-as-take {#'claim/decide (wrong-decide :keep-as-take)}
     :apply-claim-drops-title
     {#'claim/apply-claim (fn [& args] (dissoc (apply apply-claim args) :title))}
     :move-fx-clears-claim-on-review
     {#'events/move-fx
      (fn [cofx [_ {:keys [new-status]} :as event]]
        (cond-> (move-fx cofx event)
          (= "review" new-status)
          (update-in [:kanban/facade-update :payload :content] dissoc :claim)))}
     :claim-fx-claims-a-done-card
     {#'events/claim-fx
      (fn [{:keys [:kanban/entry :kanban/claim-ctx]} [_ {:keys [task-id owner steal-claim?]}]]
        (let [content (:content entry)
              verdict (claim/decide (merge claim-ctx {:claim (claim/claim-of content)
                                                      :owner owner
                                                      :steal? (true? steal-claim?)}))]
          (if (claim/refused? verdict)
            {:kanban/claim-refused (assoc verdict :task-id task-id)}
            {:kanban/facade-update
             {:task-id task-id
              :payload {:content (claim/apply-claim content nil verdict
                                                    (claim/owner-key owner) "t1")}}})))}}))

(def ^:private kill-sample
  "The states a wrong implementation is expected to fail on, for the kill list:
   every reachable state of each status, taken every 16th in BFS order, plus
   EVERY done state (a done card is rare — a handful of states against ~1600 —
   so a strided sample holds only a few, and a defect about done cards would
   fail narrowly there). Taking the sample per status keeps a status from
   vanishing from it when the reachable space grows. Sorted into BFS order so
   the failures read in exploration order."
  (delay (let [states @reachable
               position (into {} (map-indexed (fn [i s] [s i])) states)
               by-status (group-by :status states)]
           (vec (sort-by position
                         (into (mapcat (fn [group] (take-nth 16 group))
                                       (vals (dissoc by-status :done)))
                               (get by-status :done)))))))

(defn- defect-table
  "The owner table a wrong implementation is checked under: a wrong owner key
   under the table whose ids it merges, every other defect under the default."
  [defect]
  (get-in wrong-owner-keys [defect :table] :coordinators))

(def ^:private failures-of
  "The failures a wrong implementation accumulates on the kill sample, under
   its owner table."
  (memoize (fn [defect]
             (binding [*owner-table* (defect-table defect)]
               (with-redefs-fn (get (wrong-implementations) defect)
                 #(conformance-failures @kill-sample))))))

(deftest the-real-code-conforms-under-every-owner-table
  ;; the control of the owner keys: the REAL owner-key tells ling-c from LING-C
  ;; and from ling-e. The default table is checked on every reachable state
  ;; by the conformance tests above; the other two on the kill sample.
  (doseq [table (keys (dissoc owner-tables :coordinators))]
    (let [failures (binding [*owner-table* table]
                     (conformance-failures @kill-sample))]
      (is (empty? failures) (failure-message table failures)))))

(deftest the-conformance-fails-for-every-known-wrong-implementation
  ;; a few seconds per implementation on the kill sample
  (testing "control: wrong-decide without a defect is decide, under every table"
    (doseq [table (keys owner-tables)]
      (let [failures (binding [*owner-table* table]
                       (with-redefs-fn {#'claim/decide (wrong-decide :none)}
                         #(conformance-failures @kill-sample)))]
        (is (empty? failures) (failure-message table failures)))))
  (doseq [defect (keys (wrong-implementations))]
    (let [failures (failures-of defect)]
      (is (seq failures) (failure-message defect failures)))))

(deftest the-three-wrong-owner-keys-fail-broadly
  ;; not merely "fails somewhere": a wrong key mangles identity, which reaches
  ;; every owner-sensitive case, so each must fail on a large slice of the
  ;; sample. A key that failed on one or two states would be caught by luck.
  (doseq [defect (keys wrong-owner-keys)]
    (let [failures (failures-of defect)
          bound (quot (count @kill-sample) 4)]
      (is (> (count failures) bound) (failure-message defect failures)))))

(deftest the-kill-sample-holds-every-status-and-every-done-card
  ;; the old sample (every 16th state in BFS order) held 3 done states, so a
  ;; claim-fx that claims a done card failed there alone
  (let [by-status (group-by :status @kill-sample)
        reachable-by-status (group-by :status @reachable)]
    (is (= (set (keys reachable-by-status)) (set (keys by-status))))
    (is (= (count (:done reachable-by-status)) (count (:done by-status))))
    (is (< 3 (count (:done by-status))))))

;; ---------------------------------------------------------------------------
;; 5: guard conjuncts no law refutes
;; ---------------------------------------------------------------------------

(def ^:private unjustified-conjuncts
  "Golden set from claim_unjustified.edn: [transition dropped-conjunct]."
  (delay (into (sorted-set-by #(compare (pr-str %1) (pr-str %2)))
               (edn/read-string (slurp (io/resource "hive_knowledge/kanban/claim_unjustified.edn"))))))

(deftest ^:slow unjustified-guard-conjuncts-are-exactly-the-golden-set
  ;; ~3 minutes: 56 guard mutants, each model-checked exhaustively (with the
  ;; hashed model/check-machine). What survives: the five unconditional `true`
  ;; guards and the `status != done` of claim.claim/{keep,steal,reclaim,refused},
  ;; implied by their `holder != none` through done-holds-no-claim. The golden
  ;; file lists them all and says why. On demand:
  ;; clojure -M:test -m kaocha.runner --skip-meta nothing --focus-meta :slow
  (let [found (mutate/unjustified (card @compiled) model/check-machine)]
    (is (= 9 (count found)))
    (is (= @unjustified-conjuncts
           (into (sorted-set-by #(compare (pr-str %1) (pr-str %2)))
                 (map (juxt :transition :dropped)) found)))))
