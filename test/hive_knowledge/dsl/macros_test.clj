(ns hive-knowledge.dsl.macros-test
  "Facets for hive-knowledge.dsl.macros over its `m/=>` contracts: every
   expander is total over keyword-map params, names each step, and wires each
   later step only to ids declared earlier in the same expansion."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.dsl.macros :as dm]
            [hive-schemas.test :as hst]
            [hive-test.mutation :as mut]))

(defn- wired-backwards?
  "Every :depends_on id names a step declared before it; ids are unique."
  [steps]
  (let [ids (map (comp :id second) steps)]
    (and (apply distinct? ids)
         (every? true?
                 (map-indexed (fn [i [_ p]] (every? (set (take i ids)) (:depends_on p)))
                              steps)))))

(def ^:private Params
  [:map [:slots {:optional true} [:int {:min 1 :max 20}]]
   [:vulcan {:optional true} :boolean]
   [:status {:optional true} [:enum "todo" "inprogress"]]
   [:directory {:optional true} [:string {:min 1}]]
   [:plan_id {:optional true} [:string {:min 1}]]
   [:plan_path {:optional true} [:string {:min 1}]]])

(def ^:private Out [:vector dm/ExpandedSentence])

(hst/deftrifecta-from-schema expand-forge-law
  hive-knowledge.dsl.macros/expand-forge!
  {:in [:cat Params] :out Out
   :rel (fn [[p] out] (and (= ["b?" "a+" "a?"] (mapv first out)) (wired-backwards? out)
                           (= (get p :slots 5) (get-in out [1 1 :max_slots]))))
   :num-tests 100})

(hst/deftrifecta-from-schema expand-catchup-law
  hive-knowledge.dsl.macros/expand-catchup!
  {:in [:cat Params] :out Out
   :rel (fn [[p] out] (and (wired-backwards? out)
                           (= (:directory p) (get-in out [0 1 :directory]))))
   :num-tests 100})

(hst/deftrifecta-from-schema expand-plan-kb-law
  hive-knowledge.dsl.macros/expand-plan>kb
  {:in [:cat Params] :out Out
   :rel (fn [[p] out] (and (wired-backwards? out)
                           (= (select-keys p [:plan_id :plan_path])
                              (select-keys (get-in out [0 1]) [:plan_id :plan_path]))))
   :num-tests 100})

(hst/deftrifecta-from-schema expand-plan-kb-forge-law
  hive-knowledge.dsl.macros/expand-plan>kb>forge!
  {:in [:cat Params] :out Out
   :rel (fn [[p] out] (and (wired-backwards? out)
                           (= (dm/expand-plan>kb (select-keys p [:plan_id :plan_path]))
                              (subvec out 0 2))))
   :num-tests 100})

(deftest forge-defaults
  (testing "no params: 5 slots, vulcan off, surveys todo"
    (let [[[_ survey] [_ spawn]] (dm/expand-forge! {})]
      (is (= "todo" (:status survey)))
      (is (= 5 (:max_slots spawn)))
      (is (false? (:vulcan spawn)))
      (is (= "$ref:forge-survey" (:task spawn))))))

(mut/deftest-mutations forge-mutants-are-caught
  hive-knowledge.dsl.macros/expand-forge!
  [["monitor waits on nothing"
    (fn [_] [["b?" {:id "forge-survey" :status "todo"}]
             ["a+" {:id "forge-spawn" :max_slots 3 :depends_on ["forge-survey"]}]
             ["a?" {:id "forge-monitor"}]])]
   ["slots ignored"
    (fn [_] [["b?" {:id "forge-survey" :status "todo"}]
             ["a+" {:id "forge-spawn" :max_slots 5 :depends_on ["forge-survey"]}]
             ["a?" {:id "forge-monitor" :depends_on ["forge-spawn"]}]])]]
  (fn []
    (let [out (dm/expand-forge! {:slots 3})]
      (is (= 3 (get-in out [1 1 :max_slots])))
      (is (= ["forge-spawn"] (get-in out [2 1 :depends_on]))))))
