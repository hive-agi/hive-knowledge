(ns hive-knowledge.cbc.expr-closure-test
  "The card-triple spec compiles through hive-domain as it ships, within a
   bounded time, and the closure answers exactly what expr/evaluate answers."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-domain.expr :as expr]
            [hive-knowledge.cbc.card-triple :as triple]
            [hive-knowledge.cbc.expr-closure :as closure]
            [hive-knowledge.kanban.claim-model :as model]))

(def ^:private compile-deadline-ms
  "One compile of the triple spec (4878 reachable states); 63 s measured on
   the test cluster with hive-domain 0.4.11."
  240000)

(deftest the-triple-spec-compiles-within-the-deadline
  (let [started (System/nanoTime)
        run (future (triple/compile-spec))
        compiled (deref run compile-deadline-ms ::deadline-spent)]
    (println "triple spec compiled after"
             (quot (- (System/nanoTime) started) 1000000) "ms")
    (when (= ::deadline-spent compiled) (future-cancel run))
    (is (not= ::deadline-spent compiled) "compile-spec spent its deadline")
    (when (map? compiled)
      (is (= :compiled (get-in compiled [:report :status]))))))

(defn- outcome
  "The value of `(f)`, or the class of what it threw."
  [f]
  (try (f) (catch Exception e [:threw (class e)])))

(deftest the-closure-answers-what-expr-evaluate-answers
  (let [card (get-in model/spec [:machines model/machine-id])
        states (take-nth 5 (:state-domain card))
        environments (for [state (conj (vec states) (assoc (first states) :status :nowhere) {})
                           input [{:owner :a} {:owner :b} {:owner :nobody} {} nil]]
                       {:state state :input input})
        expressions (concat (mapcat (fn [t] (cons (:guard t) (vals (:updates t))))
                                    (vals (:transitions card)))
                            [[:and] [:or] [:and nil true] [:or nil false] [:implies nil false]
                             [:implies true nil] [:if [:var :missing] 1 2] [:+ 1 [:var :missing]]
                             [:in [:var :state] #{1}] [:in [:var :missing] #{1}]
                             [:in 1 [:literal [1 2]]] [:in 1 [:literal {1 2}]]
                             [:get [:var :missing] :k] [:quot 7 0]
                             [:not= 1 1 2] [:< 1 2 3] [:min 3 1 2] [:- 4] [:literal [:x]]
                             [:no-such-op 1] [:not 1 2] 42 nil
                             ;; the collection operators go to expr/evaluate
                             [:count [:literal [1 2]]] [:nth [:literal [1 2]] 1]
                             [:every [:k 0 3] [:< [:var :k] 3]]
                             ;; a fault in the second argument of :get and :in
                             [:get [:literal {:k 1}] [:var :missing]]
                             [:in [:literal 1] [:var :missing]]])]
    (doseq [e expressions]
      (is (= (mapv #(outcome (fn [] (expr/evaluate e %))) environments)
             (mapv #(outcome (fn [] ((closure/closure e) %))) environments))
          (pr-str e)))))

(deftest the-closure-reads-booleans-and-faults-as-expr-evaluate-does
  (let [same (fn [e env]
               (is (= (outcome (fn [] (expr/evaluate e env)))
                      (outcome (fn [] ((closure/closure e) env))))
                   (pr-str e)))
        boxed {:f (Boolean. false) :t (Boolean. true)}]
    (testing "a boxed Boolean decides neither :and nor :or (false? and true? test identity)"
      (doseq [e [[:and [:var :f] nil] [:or [:var :t] nil] [:and nil [:var :f]]
                 [:or nil [:var :t]] [:and [:var :f]] [:or [:var :t]]]]
        (same e boxed))
      (is (nil? ((closure/closure [:and [:var :f] nil]) boxed)))
      (is (nil? ((closure/closure [:or [:var :t] nil]) boxed))))
    (testing "an arithmetic fault stops evaluation where evaluate stops"
      (doseq [n [3 28 29 30 31 32 33 40 60 61 62 64 70]]
        (same (into [:+ [:var :missing]] (concat (repeat n 1) [[:quot 1 0]])) {})
        (same (into [:+ 1] (concat (repeat n 1) [[:var :missing] [:quot 1 0]])) {})))))
