(ns hive-knowledge.activation.block-contract-test
  "Schema-driven facets for `activation.block`: the wire shape of one
   proposal, and the one-shot stash a block render drains."
  (:require [clojure.test :refer [use-fixtures]]
            [hive-knowledge.activation.block :as block]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(use-fixtures :each (fn [t] (block/reset!) (t) (block/reset!)))

(def ^:private ProposalIn
  [:map
   ;; both required so most seeded cases pass the id-and-title gate; the
   ;; blank string and the int still reach the nil answer
   [:id [:enum "a" "b" "" :kw 7]]
   [:title [:enum "T" "U" "" 'sym]]
   [:T {:optional true} [:enum :axiom "note" ""]]
   [:via {:optional true} [:enum :refines nil]]
   [:access {:optional true} :int]])

(defn- name-str [x]
  (cond (string? x) (not-empty x) (or (keyword? x) (symbol? x)) (name x) :else nil))

(hst/deftrifecta-from-schema wire-proposal-law
  hive-knowledge.activation.block/wire-proposal
  {:in          ProposalIn
   :out         [:maybe block/WireProposal]
   ;; nil unless id AND title name something; only id/title/T/via survive
   :rel         (fn [in out]
                  (let [id (name-str (:id in)) title (name-str (:title in))]
                    (if (and id title)
                      (= out (cond-> {:id id :title title}
                               (name-str (:T in)) (assoc :T (name-str (:T in)))
                               (name-str (:via in)) (assoc :via (name-str (:via in)))))
                      (nil? out))))
   :golden-path "test/golden/activation/block-wire-proposal.edn"
   :num-tests   300})

(deftest-golden stash-and-drain-golden
  "test/golden/activation/block-stash.edn"
  (let [put     (block/put! "c1" [{:id "a" :title "A" :access 9} {:id "b"}
                                  {:id "c" :title "C"} {:id "d" :title "D"}
                                  {:id "e" :title "E"} {:id "f" :title "F"}])
        empty   (block/put! "c2" [])
        emitted (block/emitter {:caller-id "c1"})
        again   (block/emitter {:caller-id "c1"})]
    {:put put :empty-put empty :emitted emitted :second-emit again
     :drain-unknown (block/drain! "nobody")
     :no-caller (block/emitter {})}))
