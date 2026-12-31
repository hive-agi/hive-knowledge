(ns hive-knowledge.conversation-patch.state-test
  "Facets for ConvState materialization, driven by the `m/=>` contracts in
   `hive-knowledge.conversation-patch.state`. Inputs come from
   `test-gen` so msg-ids collide and every referential error is reached."
  (:require [clojure.test :refer [deftest is]]
            [hive-knowledge.conversation-patch :as cp]
            [hive-knowledge.conversation-patch.state :as cs]
            [hive-knowledge.conversation-patch.test-gen :as tg]
            [hive-schemas.test :as hst]))

(defn- ok-state [r] (:state (:ok r)))

(hst/deftrifecta-from-schema apply-op-law
  hive-knowledge.conversation-patch.state/apply-op
  {:in          [:cat tg/SmallState tg/SmallOp]
   :out         cs/ApplyOpResult
   ;; composite ops are refused; an applied op keeps :order and :msgs in step
   ;; and an add makes its msg the head.
   :rel         (fn [[s op] out]
                  (case (:adt/variant op)
                    (:conv-patch/concat :conv-patch/empty) (= :non-atomic-op (:error out))
                    (or (some? (:error out))
                        (let [s' (ok-state out)]
                          (and (= (set (:order s')) (set (keys (:msgs s'))))
                               (if (= :conv-patch/add-msg (:adt/variant op))
                                 (and (= (:msg-id op) (:head s'))
                                      (= (conj (:order s) (:msg-id op)) (:order s')))
                                 true))))))
   :golden-path "test/golden/conversation_patch/state-apply-op.edn"
   :num-tests   200})

(hst/deftrifecta-from-schema apply-patch-law
  hive-knowledge.conversation-patch.state/apply-patch
  {:in          [:cat tg/SmallState tg/SmallPatch]
   :out         cs/ApplyPatchResult
   ;; apply-patch is the left fold of apply-op over the flattened patch,
   ;; short-circuiting on the first error with the state at failure.
   :rel         (fn [[s p] out]
                  (let [expected (reduce (fn [acc op]
                                           (let [r (cs/apply-op acc op)]
                                             (if (:ok r)
                                               (ok-state r)
                                               (reduced {:error (:error r) :at acc :op op}))))
                                         s
                                         (cp/flatten-patch p))]
                    (if (:error expected)
                      (and (= (:error expected) (:error out))
                           (= (:at expected) (:state-before out))
                           (= (:op expected) (:op out)))
                      (= expected (ok-state out)))))
   :num-tests   200})

(hst/deftrifecta-from-schema messages-in-order-law
  hive-knowledge.conversation-patch.state/messages-in-order
  {:in          tg/SmallState
   :out         [:vector :map]
   :rel         (fn [s out]
                  (and (= (:order s) (mapv :msg-id out))
                       (every? #(= (dissoc % :msg-id) (get-in s [:msgs (:msg-id %)])) out)))
   :golden-path "test/golden/conversation_patch/state-messages-in-order.edn"
   :num-tests   150})

(hst/deftrifecta-from-schema message-law
  hive-knowledge.conversation-patch.state/message
  {:in          [:cat tg/SmallState tg/SmallId]
   :out         [:maybe [:map [:msg-id :string]]]
   :rel         (fn [[s id] out]
                  (if (contains? (:msgs s) id)
                    (= out (assoc (get-in s [:msgs id]) :msg-id id))
                    (nil? out)))
   :golden-path "test/golden/conversation_patch/state-message.edn"
   :num-tests   150})

(deftest make-state-fills-defaults
  (is (= cs/empty-state (cs/make-state {})))
  (is (= {:msgs {} :order [] :head nil} (cs/make-state {:msgs nil :order nil})))
  (is (= ["a"] (:order (cs/make-state {:order '("a")})))))
