(ns hive-knowledge.conversation-patch.test-gen
  "Shared input schemas for the conversation-patch facets.

   The `cp/Patch` contract generates arbitrary string msg-ids, which almost
   never collide, so the algebra's same-message branches (cancellation,
   conflicts, unknown-msg-id) are rarely reached. These :in schemas are
   subtypes of the contracts: they draw msg-ids from a three-id domain and
   build patches through the public constructors, so every branch is hit."
  (:require [hive-knowledge.conversation-patch :as cp]
            [hive-knowledge.conversation-patch.state :as cs]
            [hive-knowledge.conversation-patch.replay :as rep]))

(def SmallId
  "A msg-id drawn from a three-id domain."
  [:enum "m1" "m2" "m3"])

(defn- build-op [[k id c parent?]]
  (case k
    :add      (if parent?
                (cp/add-msg id :user c (if (= id "m1") "m2" "m1"))
                (cp/add-msg id :user c))
    :retract  (cp/retract-msg id)
    :replace  (cp/replace-msg id c)
    :amend    (cp/amend-msg id {:k c})
    :annotate (cp/annotate id {:k c})))

(def ^:private OpSpec
  [:tuple [:enum :add :add :add :retract :replace :amend :annotate]
   SmallId [:enum "a" "b"] :boolean])

(def ^:private OpSpecs
  [:vector {:gen/max 6} OpSpec])

(def SmallPatch
  "A ConvPatch over `SmallId`, built through the constructors and concat-patch."
  [:and {:gen/schema OpSpecs
         :gen/fmap   #(apply cp/concat-patch (map build-op %))}
   cp/Patch])

(def SmallOp
  "A ConvPatch that is one atomic op half the time, else a `SmallPatch`."
  [:and {:gen/schema [:tuple :boolean OpSpec OpSpecs]
         :gen/fmap   (fn [[one? spec specs]]
                       (if one?
                         (build-op spec)
                         (apply cp/concat-patch (map build-op specs))))}
   cp/Patch])

(def SmallState
  "A ConvState reached by folding the ops of a `SmallPatch` over the empty
   state, skipping each op that does not apply."
  [:and {:gen/schema SmallPatch
         :gen/fmap   (fn [p]
                       (reduce (fn [s op]
                                 (let [r (cs/apply-op s op)]
                                   (if (:ok r) (:state (:ok r)) s)))
                               cs/empty-state
                               (cp/flatten-patch p)))}
   cs/State])

(def TurnId
  "A turn id drawn from a small domain, so look-ups both hit and miss."
  [:enum "t0" "t1" "t2" "t3"])

(def SmallTurns
  "Up to four turns with ids t0.. in order, each carrying a `SmallOp`, built
   through `make-turn`."
  [:and {:gen/schema [:vector {:gen/max 4} SmallOp]
         :gen/fmap   (fn [ps]
                       (vec (map-indexed
                             (fn [i p]
                               (rep/make-turn {:turn-id        (str "t" i)
                                               :parent-turn-id (when (pos? i) (str "t" (dec i)))
                                               :patch          p}))
                             ps)))}
   [:vector rep/Turn]])
