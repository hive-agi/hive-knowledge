;; Copy of hive-domain v0.2.24 examples/hive_domain/examples/outbound.cljc
;; (`git -C hive-domain show v0.2.24:examples/hive_domain/examples/outbound.cljc`):
;; the hive-domain jar ships src/, not examples/. Three differences: the namespace,
;; the names of the priority classes, and the machine's :terminal, which hive-domain's own example declares since
;; and check asks for from 0.4.11 on (an undeclared dead end is an error).
(ns hive-knowledge.cbc.outbound-example
  "One outbound message in a bounded WhatsApp queue. Before admission it is
   a :queued candidate, not counted as live; admit sets its class. Other
   messages are a fixed background count, not independently moving entries.
   The hard limit is 4 here (1000 in production); admission requires the
   PRE-count to be strictly below 4/3/2/1 (1000/980/950/900), respectively for
   booking-agent, office-human, automated-transactional and bulk.

   The inductive invariants are state predicates with explicit step witnesses:
   - terminal-stays: admit and every status writer copy the old status to
     previous-status. If that was terminal the new status must equal it.
     This makes all four terminal statuses absorbing for these transitions,
     not for an external writer or a new message that reuses an identity.
   - attempt-budget: 0 <= adapter-calls <= attempts <= 3. Admission and retry
     reserve an attempt; start-send spends one. A reservation is not a call.
   - rejection-before-repeat: 0 <= non-acceptances <= adapter-calls and
     adapter-calls <= non-acceptances + 1. Only a definitive provider-reject
     for the pending call adds a non-acceptance. Since start-send adds exactly
     one call, each additional call needs another rejection of the preceding
     call. A timeout or an unknown result is not a rejection. The model
     trusts the caller to supply the right provider outcome for that call.
   - capacity: 0 <= live-count <= 4. Admission adds one and terminalization
     releases one. This is a bound on the modeled counter, not a proof of a
     database tally or atomic admission across multiple workers.
   - admission-thresholds: admit saves the pre-count in admitted-at (initially
     -1) and fixes the chosen class. No later step changes either. The saved
     count is below that class's threshold. This is not a permanent occupancy
     cap for a lower-priority message after it was admitted.
   - fenced-start: start-send records both the caller's epoch and a snapshot
     of current-epoch. They must match; epoch-bump does not rewrite either.
     This certifies the token at the start, not that an in-flight call is
     revoked by a later bump or that an external adapter enforces the token.

   The interpreter uses a finite domain for counts 0..4 and epochs 0 and 1.
   The kernel reasons symbolically about typed fields and every
   declared input; it does not assume the finite slice to prove these laws.
   Time (expiry is an explicit command), the sliding-window send limiter,
   the per-recipient map, payload strings, real I/O, and liveness are out of
   scope. Eventually reaching a terminal status is a liveness question,
   not a proven guarantee."
  (:require [hive-domain.core :as domain]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho

(def model-limit 4)
(def admission-thresholds
  {:booking-agent model-limit
   :office-human 3
   :automated-transactional 2
   :bulk 1})

(def ^:private statuses [:queued :sending :sent :failed :cancelled :expired])
(def ^:private terminals #{:sent :failed :cancelled :expired})
(def ^:private max-attempts 3)
(def ^:private epochs [0 1])

(def ^:private initial
  {:status :queued :previous-status :queued :priority-class :bulk
   :attempts 0 :adapter-calls 0 :non-acceptances 0 :live-count 0 :admitted-at -1
   :epoch 0 :current-epoch 0 :epoch-at-start 0})

(defn- live-phases []
  ;; [status previous-status reservations calls definitive rejections].
  (mapcat (fn [n]
            (let [previous (dec n)]
              (cond-> [[:queued (if (= n 1) :queued :sending) n previous previous]
                       [:sending :queued n n previous]]
                (< n max-attempts) (conj [:queued :sending n n n]))))
          (range 1 (inc max-attempts))))

(defn- phases []
  (let [live (live-phases)]
    (concat live
            (for [[phase _ attempts calls rejections] live
                  terminal (case phase :queued [:cancelled :expired] :sending [:sent])]
              [terminal phase attempts calls rejections])
            [[:failed :sending max-attempts max-attempts max-attempts]])))

(defn- finite-slice []
  ;; Enumerate all admission counts plus the lifecycle phases for each class.
  ;; Include mismatched start tokens so domain membership cannot hide the bug.
  (into
   (vec (for [total (range (inc model-limit)), current epochs]
          (assoc initial :live-count total :current-epoch current)))
   (for [[class threshold] admission-thresholds
         background (range threshold)
         [status previous attempts calls rejections] (phases)
         current epochs
         snapshot (if (zero? calls) [0] (filter #(<= % current) epochs))
         token (if (zero? calls) [0] epochs)]
     {:status status :previous-status previous :priority-class class
      :attempts attempts :adapter-calls calls :non-acceptances rejections
      :live-count (if (terminals status) background (inc background))
      :admitted-at background :epoch token :current-epoch current :epoch-at-start snapshot})))

(def ^:private status [:get [:var :state] :status])
(def ^:private previous-status [:get [:var :state] :previous-status])
(def ^:private priority-class [:get [:var :state] :priority-class])
(def ^:private attempts [:get [:var :state] :attempts])
(def ^:private adapter-calls [:get [:var :state] :adapter-calls])
(def ^:private non-acceptances [:get [:var :state] :non-acceptances])
(def ^:private live-count [:get [:var :state] :live-count])
(def ^:private admitted-at [:get [:var :state] :admitted-at])
(def ^:private epoch [:get [:var :state] :epoch])
(def ^:private current-epoch [:get [:var :state] :current-epoch])
(def ^:private epoch-at-start [:get [:var :state] :epoch-at-start])

(def ^:private offered-epoch [:get [:var :input] :epoch])
(def ^:private next-status [:get [:var :input] :next-status])

(def ^:private offered-class [:get [:var :input] :priority-class])

(defn- below-class-thresholds [class-expr count-expr]
  (mapv (fn [[class threshold]]
          [:implies [:= class-expr class] [:< count-expr threshold]])
        admission-thresholds))

(def ^:private admitted-queued
  [:and [:= status :queued] [:>= admitted-at 0]])

(def ^:private ready-to-send
  [:and admitted-queued
   [:< adapter-calls attempts]
   [:= non-acceptances adapter-calls]])

(def ^:private pending-call
  [:and [:= status :sending] [:< non-acceptances adapter-calls] [:> live-count 0]])

(def ^:private no-input [:outbound/no-input [{}]])

(defn- transition [id [input values] guard updates]
  {:id id :state :outbound/state :input input :input-domain values
   :guard guard :updates updates})

(defn- terminal-updates [terminal]
  {:status terminal :previous-status status :live-count [:- live-count 1]})

(defn- invariant [assertion]
  {:kind :invariant :params {:state :outbound/state}
   ;; These are not theorems of arbitrary snapshots. The machine's Ansatz
   ;; facet generates Init/Step obligations for its :invariants instead.
   :assert assertion :targets #{:recife}})

(def spec
  {:domain/id :outbound/v1
   :domain/version "0.1.0-prototype"

   :types
   (let [status-type (into [:enum] statuses)
         epoch-type [:int {:min (first epochs) :max (peek epochs)}]]
     {:outbound/status status-type
      :outbound/priority-class (into [:enum] (keys admission-thresholds))
      :outbound/epoch epoch-type
      :outbound/state
      [:map {:closed true}
       [:status :outbound/status]
       [:previous-status :outbound/status]
       [:priority-class :outbound/priority-class]
       ;; Prove the counter bounds; do not give them to the kernel as schema
       ;; hypotheses on the successor.
       [:attempts :int]
       [:adapter-calls :int]
       [:non-acceptances :int]
       [:live-count :int]
       [:admitted-at :int]
       [:epoch :outbound/epoch]
       [:current-epoch :outbound/epoch]
       [:epoch-at-start :outbound/epoch]]
      :outbound/no-input [:map {:closed true}]
      :outbound/admit-input [:map {:closed true} [:priority-class :outbound/priority-class]]
      :outbound/send-input [:map {:closed true} [:epoch :outbound/epoch]]
      :outbound/reject-input
      [:map {:closed true} [:next-status [:enum :queued :failed]] [:slots-released [:enum 0 1]]]})

   :laws
   {:outbound/terminal-stays
    (invariant [:implies [:in previous-status terminals] [:= status previous-status]])
    :outbound/attempt-budget
    (invariant [:and [:>= adapter-calls 0] [:<= adapter-calls attempts]
                [:<= attempts max-attempts]])
    :outbound/rejection-before-repeat
    (invariant [:and [:>= non-acceptances 0] [:<= non-acceptances adapter-calls]
                [:<= adapter-calls [:+ non-acceptances 1]]])
    :outbound/capacity
    (invariant [:and [:>= live-count 0] [:<= live-count model-limit]])
    :outbound/admission-thresholds
    (invariant (into [:and [:>= admitted-at -1]] (below-class-thresholds priority-class admitted-at)))
    :outbound/fenced-start
    (invariant [:= epoch epoch-at-start])
    :outbound/eventually-terminal
    {:kind :liveness :params {:state :outbound/state}
     :assert [:in status terminals] :targets #{:recife}}}

   :machines
   {:outbound/message
    {:state :outbound/state
     :initial initial
     :state-domain (finite-slice)
     :invariants [:outbound/terminal-stays :outbound/attempt-budget
                  :outbound/rejection-before-repeat :outbound/capacity
                  :outbound/admission-thresholds :outbound/fenced-start]
     :liveness [:outbound/eventually-terminal]
     :terminal [:in status terminals]
     :transitions
     {:outbound/admit
      (transition :outbound/admit
                  [:outbound/admit-input (mapv #(hash-map :priority-class %) (keys admission-thresholds))]
                  (into [:and [:= status :queued] [:= admitted-at -1] [:= attempts 0]]
                        (below-class-thresholds offered-class live-count))
                  {:priority-class offered-class :admitted-at live-count
                   :previous-status status
                   :live-count [:+ live-count 1] :attempts 1})
      :outbound/start-send
      (transition :outbound/start-send [:outbound/send-input (mapv #(hash-map :epoch %) epochs)]
                  [:and ready-to-send [:= offered-epoch current-epoch]]
                  {:status :sending :previous-status status :adapter-calls [:+ adapter-calls 1]
                   :epoch offered-epoch :epoch-at-start current-epoch})
      :outbound/provider-accept
      (transition :outbound/provider-accept no-input pending-call (terminal-updates :sent))
      :outbound/provider-reject
      ;; Two finite outcomes encode the branch without an Expr :if. Only at
      ;; exhaustion does the rejection terminalize and release the slot.
      (transition :outbound/provider-reject
                  [:outbound/reject-input [{:next-status :queued :slots-released 0}
                                           {:next-status :failed :slots-released 1}]]
                  [:and pending-call
                   [:or [:and [:= next-status :queued] [:< attempts max-attempts]]
                    [:and [:= next-status :failed] [:= attempts max-attempts]]]]
                  {:status next-status :previous-status status
                   :non-acceptances [:+ non-acceptances 1]
                   :live-count [:- live-count [:get [:var :input] :slots-released]]})
      :outbound/retry
      (transition :outbound/retry no-input
                  [:and admitted-queued [:> attempts 0] [:< attempts max-attempts]
                   [:= attempts adapter-calls] [:= non-acceptances adapter-calls]]
                  {:attempts [:+ attempts 1]})
      :outbound/cancel
      (transition :outbound/cancel no-input [:and admitted-queued [:> live-count 0]]
                  (terminal-updates :cancelled))
      :outbound/expire
      (transition :outbound/expire no-input [:and admitted-queued [:> live-count 0]]
                  (terminal-updates :expired))
      :outbound/epoch-bump
      (transition :outbound/epoch-bump no-input [:< current-epoch (peek epochs)]
                  {:current-epoch [:+ current-epoch 1]})}}}})

(def defective-spec
  "Identical to the correct machine except that start-send omits the fence.
   It still records both epochs, so :outbound/fenced-start fails inductively."
  (-> spec
      (assoc :domain/id :outbound/unfenced-v1)
      (assoc :machines
             {:outbound/unfenced
              (assoc-in (get-in spec [:machines :outbound/message])
                        [:transitions :outbound/start-send :guard] ready-to-send)})))

(defn compile-spec
  "Compile the outbound example on demand."
  []
  (domain/compile-domain spec))
