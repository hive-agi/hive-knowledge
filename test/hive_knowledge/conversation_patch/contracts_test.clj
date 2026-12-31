(ns hive-knowledge.conversation-patch.contracts-test
  "Trifectas for the ConvPatch constructors and query helpers, driven by the
   `m/=>` contracts in `hive-knowledge.conversation-patch`.

   Each :rel is written from the docstring: constructors carry their arguments
   into the named variant, `concat-patch` flattens and drops empties,
   `flatten-patch` leaves no composite op, and `touched-msg-ids` is the set of
   msg-ids of the flattened ops."
  (:require [clojure.test :refer [deftest is]]
            [hive-knowledge.conversation-patch :as cp]
            [hive-schemas.test :as hst]))

(def ^:private atomic-variants
  #{:conv-patch/add-msg :conv-patch/retract-msg :conv-patch/replace-msg
    :conv-patch/amend-msg :conv-patch/annotate})

(defn- empty-patch? [p] (= :conv-patch/empty (:adt/variant p)))

(hst/deftrifecta-from-schema retract-msg-law
  hive-knowledge.conversation-patch/retract-msg
  {:in          [:cat cp/MsgId]
   :out         cp/AtomicOp
   :rel         (fn [[id] out]
                  (and (= :conv-patch/retract-msg (:adt/variant out))
                       (= id (:msg-id out))))
   :golden-path "test/golden/conversation_patch/retract-msg.edn"
   :num-tests   100})

(hst/deftrifecta-from-schema replace-msg-law
  hive-knowledge.conversation-patch/replace-msg
  {:in          [:cat cp/MsgId :string]
   :out         cp/AtomicOp
   :rel         (fn [[id c] out]
                  (and (= :conv-patch/replace-msg (:adt/variant out))
                       (= id (:msg-id out))
                       (= c (:new-content out))))
   :golden-path "test/golden/conversation_patch/replace-msg.edn"
   :num-tests   100})

(hst/deftrifecta-from-schema amend-msg-law
  hive-knowledge.conversation-patch/amend-msg
  {:in          [:cat cp/MsgId [:map-of {:gen/max 3} :keyword :string]]
   :out         cp/AtomicOp
   :rel         (fn [[id mm] out]
                  (and (= :conv-patch/amend-msg (:adt/variant out))
                       (= id (:msg-id out))
                       (= mm (:merge out))))
   :golden-path "test/golden/conversation_patch/amend-msg.edn"
   :num-tests   100})

(hst/deftrifecta-from-schema annotate-law
  hive-knowledge.conversation-patch/annotate
  {:in          [:cat cp/MsgId [:map-of {:gen/max 3} :keyword :string]]
   :out         cp/AtomicOp
   :rel         (fn [[id ann] out]
                  (and (= :conv-patch/annotate (:adt/variant out))
                       (= id (:msg-id out))
                       (= ann (:annotations out))))
   :golden-path "test/golden/conversation_patch/annotate.edn"
   :num-tests   100})

(hst/deftrifecta-from-schema flatten-patch-law
  hive-knowledge.conversation-patch/flatten-patch
  {:in          cp/Patch
   :out         [:vector cp/AtomicOp]
   :rel         (fn [p out]
                  (and (every? (comp atomic-variants :adt/variant) out)
                       (case (:adt/variant p)
                         :conv-patch/empty  (= [] out)
                         :conv-patch/concat (= out (into [] (mapcat cp/flatten-patch) (:patches p)))
                         (= [p] out))))
   :golden-path "test/golden/conversation_patch/flatten-patch.edn"
   :num-tests   150})

(hst/deftrifecta-from-schema op-msg-id-law
  hive-knowledge.conversation-patch/op-msg-id
  {:in          cp/Patch
   :out         [:maybe cp/MsgId]
   :rel         (fn [p out]
                  (if (atomic-variants (:adt/variant p))
                    (= out (:msg-id p))
                    (nil? out)))
   :golden-path "test/golden/conversation_patch/op-msg-id.edn"
   :num-tests   150})

(hst/deftrifecta-from-schema touched-msg-ids-law
  hive-knowledge.conversation-patch/touched-msg-ids
  {:in          cp/Patch
   :out         [:set cp/MsgId]
   :rel         (fn [p out]
                  (= out (set (map :msg-id (cp/flatten-patch p)))))
   :golden-path "test/golden/conversation_patch/touched-msg-ids.edn"
   :num-tests   150})

(hst/deftrifecta-from-schema concat-patch-law
  hive-knowledge.conversation-patch/concat-patch
  {:in          [:cat [:* {:gen/max 4} [:maybe cp/Patch]]]
   :out         cp/Patch
   :rel         (fn [ps out]
                  (let [kept (remove #(or (nil? %) (empty-patch? %)) ps)]
                    (and (= (mapcat cp/flatten-patch kept) (cp/flatten-patch out))
                         (case (count kept)
                           0 (empty-patch? out)
                           1 (= (first kept) out)
                           (= (vec kept) (:patches out))))))
   :golden-path "test/golden/conversation_patch/concat-patch.edn"
   :num-tests   150})

(deftest add-msg-arities-carry-every-field
  (let [root  (cp/add-msg "m1" :user "hi")
        child (cp/add-msg "m2" :assistant "yo" "m1")]
    (is (= {:msg-id "m1" :role :user :content "hi" :parent nil}
           (select-keys root [:msg-id :role :content :parent])))
    (is (= "m1" (:parent child)))
    (is (= :conv-patch/add-msg (:adt/variant child)))))
