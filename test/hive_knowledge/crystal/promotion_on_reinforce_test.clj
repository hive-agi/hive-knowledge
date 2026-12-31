(ns hive-knowledge.crystal.promotion-on-reinforce-test
  "The reinforcement-time promotion: the pure decision, then the handler
   against a recording KG."
  (:require [clojure.test :refer [deftest is]]
            [hive-knowledge.crystal.hooks :as hooks]
            [hive-knowledge.init :as init]))

(defn- recording-kg
  "A KG whose `existing` set holds [from to relation] triples and whose
   add-edge records its argument in `added`."
  [existing added]
  {:check-edge-exists (fn [from to relation] (contains? existing [from to relation]))
   :add-edge          (fn [edge] (swap! added conj edge) (:from edge))})

(def ^:private crossing
  {:edge-id "e1" :from "a" :to "b" :relation :co-accessed
   :previous-confidence 0.6 :confidence 0.7 :scope "hive"})

(deftest a-crossing-reinforcement-adds-one-depends-on-edge
  (let [added (atom [])]
    (with-redefs [init/get-kg-impl (constantly (recording-kg #{} added))]
      (hooks/handle-reinforce crossing))
    (is (= [{:from "a" :to "b" :relation :depends-on :scope "hive"}]
           (mapv #(select-keys % [:from :to :relation :scope]) @added)))))

(deftest an-existing-depends-on-edge-in-either-direction-blocks-the-promotion
  (doseq [existing [#{["a" "b" :depends-on]} #{["b" "a" :depends-on]}]]
    (let [added (atom [])]
      (with-redefs [init/get-kg-impl (constantly (recording-kg existing added))]
        (hooks/handle-reinforce crossing))
      (is (empty? @added) (str "existing " existing)))))

(deftest a-reinforcement-that-does-not-cross-never-reads-the-kg
  (with-redefs [init/get-kg-impl (fn [] (throw (ex-info "KG was read" {})))]
    (is (nil? (hooks/handle-reinforce
               (assoc crossing :previous-confidence 0.4 :confidence 0.5))))
    (is (nil? (hooks/handle-reinforce
               (assoc crossing :previous-confidence 0.8 :confidence 0.9))))))

;; ============================================================
;; Pure decision: promotion-decision
;; ============================================================

(deftest promotion-decision-promotes-when-confidence-crosses-threshold
  (is (= :promote
         (hooks/promotion-decision
          {:relation :co-accessed :confidence 0.7 :previous-confidence 0.6}
          0.7))
      "Promotes when confidence crosses threshold from below"))

(deftest promotion-decision-does-not-promote-below-threshold
  (is (nil? (hooks/promotion-decision
             {:relation :co-accessed :confidence 0.6 :previous-confidence 0.3}
             0.7))
      "Does not promote when confidence is below threshold"))

(deftest promotion-decision-does-not-promote-already-above
  (is (nil? (hooks/promotion-decision
             {:relation :co-accessed :confidence 0.9 :previous-confidence 0.8}
             0.7))
      "Does not promote when both old and new confidence are above threshold"))

(deftest promotion-decision-does-not-promote-wrong-relation
  (is (nil? (hooks/promotion-decision
             {:relation :depends-on :confidence 0.7 :previous-confidence 0.3}
             0.7))
      "Does not promote for non-co-accessed relation"))

(deftest promotion-decision-handles-nil-previous-confidence
  ;; Edge loaded from neighbourhood that didn't have :kg-edge/confidence
  (is (= :promote (hooks/promotion-decision
                   {:relation :co-accessed :confidence 0.7 :previous-confidence nil}
                   0.7))
      "Promotes when previous-confidence is nil (unknown) and new is at threshold"))

(deftest promotion-decision-exact-threshold-crossing
  (is (= :promote (hooks/promotion-decision
                   {:relation :co-accessed :confidence 0.7 :previous-confidence 0.69}
                   0.7))
      "Promotes at exact threshold crossing"))